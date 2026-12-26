package main
import "base:runtime"

// ASTRA-6.2 Use target pointer layout and a u64 element count for slices.
TypeKind :: enum {
    Invalid,
    Generic,
    // basics
    // unsigned int
    UInt64,
    UInt32,
    UInt16,
    UInt_8,
    // signed int
    Int64,
    Int32,
    Int16,
    Int_8,
    // floating point
    Flt64,
    Flt32,
    // OPUS-5.5: Flt16 and Flt_8 removed (f16 / f8); f32 is the smallest float for now
    // rune (just a byte/i8)
    Rune,
    // byte (i8)
    Byte,
    // bool (i1)
    Bool,
    // aggregate
    Struct,
    Union, // untagged, all fields at offset 0
    Enum,  // ENUM: backed by an integer base type, never generic
    // pointer stuff
    Slice, // { ptr, u64 element count }
    Pointer,
    Function, // ptr
    // literals
    UntypedInteger,
    UntypedFloat,
    UntypedStruct,
    UntypedSelector,
    String,
    FixedSizeArray,
    Any,
    Void,
    Results, // an ordered return signature, never a Gala value
}

Field :: struct {
    name: string,
    type: TypeId,
}

// ENUM
EnumVariant :: struct {
    name:  string,
    value: i64,
}

Type :: struct {
    name: string,
    kind: TypeKind,
    ptr: TypeId,
    fn: FunctionType,
    results: []TypeId,
    // Structs and named unions share template identity and type arguments.
    structure: struct {
        is_anonymous:       bool,
        is_generic:         bool,
        generic_parameters: []TypeId,
        fields: []Field,
        // set on instances only (0 = not an instance)
        template: TypeId,
        args:     []TypeId,
    },
    union_fields: []Field, // Raw union layout, including the payload of a tagged union
    // ENUM: named enums are nominal (not interned), anonymous ones are
    // structural and interned. Never generic either way.
    enumeration: struct {
        is_anonymous: bool,
        base:         TypeId, // integer type, Int32 if no `: type` is written
        variants:     []EnumVariant,
    },
    fixed_size_array: struct { type: TypeId, size: int },
    slice: struct{type: TypeId},
}
// Tagged unions use struct layout. Only untagged unions use union_fields.
aggregate_fields :: proc(t: ^Type) -> []Field {
    assert(t.kind == .Struct || t.kind == .Union)
    if t.kind == .Union do return t.union_fields
    return t.structure.fields
}

set_aggregate_fields :: proc(t: ^Type, fields: []Field) {
    assert(t.kind == .Struct || t.kind == .Union)
    if t.kind == .Union {
        t.union_fields = fields
    } else {
        t.structure.fields = fields
    }
}

FnParam :: struct {
    name: string,
    ty: TypeId,
}
FnGenericParam :: struct {
    name: string,
    ty: TypeId,
}
FnDefaultParam :: struct {
    name: string,
    ty: TypeId,
    inferred: bool,
    expr: ExprId,
    // types aren't interned, each function has it's own type
    obj:  ObjId, // for typechecking defaults and updating objects
}
FunctionType :: struct {
    args: []FnParam,
    type_args: []FnParam, // name (if needed) and generic type id
    ret_ty: TypeId,
    // wether it's a generic template - used for compile time
    is_generic: bool,
    // if it's generic - can't be generic and extern at the same time
    is_extern: bool,
    is_variadic: bool,
    variadic_name: string,
    variadic_ty, effective_variadic_ty: TypeId,
    generic: struct {
        template_id: int,
        generic_args: []FnGenericParam,
    },
    default_args: []FnDefaultParam,
}

// ---- classification helpers ----

is_integer_signed :: proc(id: TypeId) -> bool {
    k := get_type(id).kind
    #partial switch k {
    case .Int64, .Int32, .Int16, .Int_8: return true
    }
    return false
}

is_integer_unsigned :: proc(id: TypeId) -> bool {
    k := get_type(id).kind
    #partial switch k {
    case .UInt64, .UInt32, .UInt16, .UInt_8: return true
    }
    return false
}

is_integer :: proc(id: TypeId) -> bool {
    return is_integer_signed(id) || is_integer_unsigned(id)
}

is_byte_like :: proc(id: TypeId) -> bool {
    k := get_type(id).kind
    return k == .Rune || k == .Byte
}

is_float :: proc(id: TypeId) -> bool {
    k := get_type(id).kind
    #partial switch k {
    case .Flt64, .Flt32: return true // OPUS-5.5: f16 / f8 removed
    }
    return false
}

is_numeric_typed :: proc(id: TypeId) -> bool {
    return is_integer(id) || is_float(id) || is_byte_like(id)
}

is_numeric_untyped :: proc(id: TypeId) -> bool {
    k := get_type(id).kind
    return k == .UntypedInteger || k == .UntypedFloat
}

is_numeric :: proc(id: TypeId) -> bool {
    return is_numeric_typed(id) || is_numeric_untyped(id)
}

// ---- enums ----  ENUM

is_enum :: proc(id: TypeId) -> bool {
    return get_type(id).kind == .Enum
}

is_anonymous_enum :: proc(id: TypeId) -> bool {
    t := get_type(id)
    return t.kind == .Enum && t.enumeration.is_anonymous
}

// bases are integers only (signed or unsigned)
is_valid_enum_base :: proc(id: TypeId) -> bool {
    return is_integer(id)
}

enum_base :: proc(id: TypeId) -> (TypeId, bool) {
    t := get_type(id)
    if t.kind != .Enum do return {}, false
    return t.enumeration.base, true
}

enum_variant_value :: proc(id: TypeId, name: string) -> (i64, bool) {
    t := get_type(id)
    if t.kind != .Enum do return 0, false
    for v in t.enumeration.variants {
        if v.name == name do return v.value, true
    }
    return 0, false
}

// does a variant value fit in the base? e.g. 300 doesn't fit in u8
enum_value_fits :: proc(base: TypeId, v: i64) -> bool {
    bits := uint(type_size(base) * 8)
    if is_integer_signed(base) {
        if bits >= 64 do return true
        lo := -(i64(1) << (bits - 1))
        hi :=  (i64(1) << (bits - 1)) - 1
        return v >= lo && v <= hi
    }
    if v < 0 do return false
    if bits >= 64 do return true
    return v < (i64(1) << bits)
}

// ASTRA-6.2 A target pointer followed by a naturally aligned u64.
slice_header_size :: proc() -> int {
    return align_up(compilation_word_bytes, 8) + 8
}

// Sizes for fixed-width kinds only. Struct/FixedSizeArray need the full Type
// (to walk fields/elem type via TypeId), so those take Type not TypeKind.
// ASTRA-6.2 Use target layout when sizing pointer-like types.
type_kind_size :: proc(k: TypeKind) -> int {
    #partial switch k {
    case .UInt64, .Int64, .Flt64:      return 8
    case .UInt32, .Int32, .Flt32:      return 4
    case .UInt16, .Int16:              return 2 // OPUS-5.5: f16 / f8 removed
    case .UInt_8, .Int_8:              return 1
    case .Rune, .Byte, .Bool:          return 1
    case .Pointer, .Function:          return compilation_word_bytes
    case .String, .Slice:              return slice_header_size()
    }
    return 0 // caller should fall back to type_size for aggregates
}

align_up :: proc(n, align: int) -> int {
    return (n + align - 1) / align * align
}

// Alignment of a type in bytes, matching LLVM's layout for non-packed types:
// scalars align to their size, ptr+len pairs (slice, string, any) align to 8,
// arrays align like their element, structs like their most-aligned field.
// Enums align like their base. Empty structs have alignment 1.
type_align_active: map[TypeId]struct{}

type_align :: proc(type_id: TypeId, loc := #caller_location) -> int {
    // ASTRA 6.2 FIX: Reject recursive by-value layout instead of overflowing the stack.
    if type_id in type_align_active {
        gala_panic("Recursive by-value type layout.")
    }
    type_align_active[type_id] = {}
    defer delete_key(&type_align_active, type_id)
    // ASTRA 6.2 FIX: Keep deferred cleanup in a returning wrapper, not a diverging scope.
    return type_align_impl(type_id, loc)
}

// ASTRA-6.2 Use target pointer layout and a u64 element count for slices.
type_align_impl :: proc(type_id: TypeId, loc: runtime.Source_Code_Location) -> int {
    ty := get_type(type_id)
    #partial switch ty.kind {
    case .Pointer, .Function:
        return compilation_word_bytes
    case .UInt64, .Int64, .Flt64:
        return 8
    case .UInt32, .Int32, .Flt32:
        return 4
    case .UInt16, .Int16: // OPUS-5.5: f16 / f8 removed
        return 2
    case .UInt_8, .Int_8, .Byte, .Rune, .Bool: // OPUS-5.5: f8 removed
        return 1
    case .Slice, .String, .Any:
        return 8
    case .FixedSizeArray:
        return type_align(ty.fixed_size_array.type, loc)
    case .Enum: // ENUM
        return type_align(ty.enumeration.base, loc)
    case .Struct:
        if is_generic(type_id) {
            gala_panicf("type_align called on generic struct \"%s\" from %v", ty.name, loc)
        }
        max_align := 1
        for f in ty.structure.fields {
            max_align = max(max_align, type_align(f.type, loc))
        }
        return max_align
    case .Union:
        max_align := 1
        for f in ty.union_fields do max_align = max(max_align, type_align(f.type, loc))
        return max_align
    case .Generic:
        gala_panicf("type_align called on generic type \"%s\" from %v", ty.name, loc)
    case:
        gala_panic("type_align: unhandled kind", ty.kind)
    }
    gala_panic("type_align: unhandled kind", ty.kind)
}

// Size of a type in bytes, matching LLVM's layout for non-packed types:
// fields sit at their natural alignment, and the struct's total size is
// rounded up to its own alignment (trailing padding), so arrays of
// structs stay aligned. Enums are the size of their base.
type_size_active: map[TypeId]struct{}

type_size :: proc(type_id: TypeId, loc := #caller_location) -> int {
    // ASTRA 6.2 FIX: Reject recursive by-value layout instead of overflowing the stack.
    if type_id in type_size_active {
        gala_panic("Recursive by-value type layout.")
    }
    type_size_active[type_id] = {}
    defer delete_key(&type_size_active, type_id)
    // ASTRA 6.2 FIX: Keep deferred cleanup in a returning wrapper, not a diverging scope.
    return type_size_impl(type_id, loc)
}

// ASTRA-6.2 Use target pointer layout and a u64 element count for slices.
type_size_impl :: proc(type_id: TypeId, loc: runtime.Source_Code_Location) -> int {
    ty := get_type(type_id)
    #partial switch ty.kind {
    case .Pointer, .Function:
        return compilation_word_bytes
    case .UInt64, .Int64, .Flt64:
        return 8
    case .UInt32, .Int32, .Flt32:
        return 4
    case .UInt16, .Int16: // OPUS-5.5: f16 / f8 removed
        return 2
    case .UInt_8, .Int_8, .Byte, .Rune, .Bool: // OPUS-5.5: f8 removed
        return 1
    case .Slice, .String, .Any:
        return slice_header_size()
    case .FixedSizeArray:
        // an element's size is already a multiple of its alignment
        return ty.fixed_size_array.size * type_size(ty.fixed_size_array.type, loc)
    case .Enum: // ENUM
        return type_size(ty.enumeration.base, loc)
    case .Struct:
        if is_generic(type_id) {
            gala_panicf("type_size called on generic struct \"%s\" from %v", ty.name, loc)
        }
        offset := 0
        max_align := 1
        for f in ty.structure.fields {
            a := type_align(f.type, loc)
            offset = align_up(offset, a)
            offset += type_size(f.type, loc)
            max_align = max(max_align, a)
        }
        // trailing padding
        return align_up(offset, max_align)
    // type_size
    case .Union:
        size, max_align := 0, 1
        for f in ty.union_fields {
            size = max(size, type_size(f.type, loc))
            max_align = max(max_align, type_align(f.type, loc))
        }
        return align_up(size, max_align)
    case .Generic:
        gala_panicf("type_size called on generic type \"%s\" from %v", ty.name, loc)
    case:
        gala_panic("type_size: unhandled kind", ty.kind)
    }
    gala_panic("type_size: unhandled kind", ty.kind)
}
// ASTRA-6.2 Use target pointer layout and a u64 element count for slices.
type_size_no_abi :: proc(id: TypeId) -> int {
    t := get_type(id)

    #partial switch t.kind {
    case .Struct, .Union, .Enum: // ENUM
        return type_size(id)
    case .Slice:
        return slice_header_size()

    case .FixedSizeArray:
        return t.fixed_size_array.size * type_size(t.fixed_size_array.type)

    case .Pointer, .Function:
        return compilation_word_bytes

    case .Any: return 16; // { ptr + type_id }
    case:
        return type_kind_size(t.kind)
    }
    panic("impl")
}

// ---- type identity ----
// "Are these the same type?" and nothing else: no `any` wildcard, no untyped
// literal reduction (those live in assignable / unify_binop in the type checker).
//   structs   nominal: same id, or different types
//   enums     named: nominal. anonymous: structural (same base, same
//             variant names, values and order)
//   unions    always anonymous, so structural (same fields, names and order)
//   functions structural (never interned, see new_fn_type); arg names ignored
//   pointer / slice / array: structural over their element types

type_equal :: proc(l, r: Type) -> bool {
    if l.kind != r.kind do return false

    switch l.kind {
    case .Invalid:
        return false

    case .Generic:
        // Generic placeholders are not concrete types.
        return false

    case .Results: return type_lists_equal(l.results, r.results)
    case .Struct:
        // Named structs are nominal: identity is the TypeId, which types_equal
        // already checked. Anonymous structs are structural: same fields,
        // same names, same order.
        if !l.structure.is_anonymous || !r.structure.is_anonymous do return false
        if len(l.structure.fields) != len(r.structure.fields) do return false
        for i in 0..<len(l.structure.fields) {
            a, b := l.structure.fields[i], r.structure.fields[i]
            if a.name != b.name || !types_equal(a.type, b.type) do return false
        }
        return true
    case .UntypedStruct:
        return false // each literal is its own type, ids were compared already

    case .Enum: // ENUM
        // Same story as structs: named enums are nominal (TypeId already
        // compared by types_equal), anonymous ones are structural.
        if !l.enumeration.is_anonymous || !r.enumeration.is_anonymous do return false
        if !types_equal(l.enumeration.base, r.enumeration.base) do return false
        if len(l.enumeration.variants) != len(r.enumeration.variants) do return false
        for i in 0..<len(l.enumeration.variants) {
            a, b := l.enumeration.variants[i], r.enumeration.variants[i]
            if a.name != b.name || a.value != b.value do return false
        }
        return true

    case .Function:
        if l.fn.is_generic != r.fn.is_generic do return false
        // ASTRA-6.2 FIX: Only variadic functions have a distinct C argument ABI,
        if l.fn.is_variadic && l.fn.is_extern != r.fn.is_extern do return false
        if l.fn.is_variadic != r.fn.is_variadic do return false

        if l.fn.is_generic do return false

        if len(l.fn.args) != len(r.fn.args) do return false

        // ASTRA-6.2 FIX: Defaulted parameters occupy real ABI slots,
        if len(l.fn.default_args) != len(r.fn.default_args) do return false
        for d, i in l.fn.default_args {
            if !types_equal(d.ty, r.fn.default_args[i].ty) do return false
        }
        if !types_equal(l.fn.ret_ty, r.fn.ret_ty) do return false

        for i in 0..<len(l.fn.args) {
            if !types_equal(l.fn.args[i].ty, r.fn.args[i].ty) do return false
        }

        if l.fn.is_variadic {
            if !types_equal(l.fn.variadic_ty, r.fn.variadic_ty) do return false
        }

        return true

    case .Pointer:
        return types_equal(l.ptr, r.ptr)

    case .Slice:
        return types_equal(l.slice.type, r.slice.type)

    case .FixedSizeArray:
        return l.fixed_size_array.size == r.fixed_size_array.size &&
               types_equal(l.fixed_size_array.type, r.fixed_size_array.type)

    case .Union:
        // OPUS-5.5: named unions are nominal (TypeId already compared by types_equal)
        if l.name != "" || r.name != "" do return false
        if len(l.union_fields) != len(r.union_fields) do return false
        for i in 0..<len(l.union_fields) {
            a, b := l.union_fields[i], r.union_fields[i]
            if a.name != b.name || !types_equal(a.type, b.type) do return false
        }
        return true
    case .String,
         .UInt64, .UInt32, .UInt16, .UInt_8,
         .Int64, .Int32, .Int16, .Int_8,
         .Flt64, .Flt32, // OPUS-5.5: f16 / f8 removed
         .Rune, .Byte, .Bool, .Void, .Any,
         .UntypedInteger, .UntypedFloat:
        return true
    case .UntypedSelector: return false
    }

    return false
}

// OPUS-5.5: the id `type_id(...)` reports for a type, at run time and at
// compile time. Every type is its own identity, except function types: each
// function declaration gets its own TypeId (it carries its own default
// arguments), but equal signatures are equal types (types_equal), so they
// must share one type id. The earliest function type with the signature is
// used, which is the same answer whichever of the equal types is asked about.
type_identity :: proc(t: TypeId) -> TypeId {
    if get_type(t).kind != .Function do return t
    for _, i in get_ctx().types {
        candidate := TypeId(i)
        if candidate == t do break
        if get_type(candidate).kind == .Function && types_equal(candidate, t) do return candidate
    }
    return t
}

// OPUS-5.5: element-wise types_equal, for type argument lists.
type_lists_equal :: proc(a, b: []TypeId) -> bool {
    if len(a) != len(b) do return false
    for t, i in a {
        if !types_equal(t, b[i]) do return false
    }
    return true
}

// OPUS-5.5: types are equal only when their TypeIds are, except function
// types, which are compared by signature (each declaration gets its own id;
// type_identity gives them one shared type id).
// Structural types (pointers, slices, arrays, anonymous structs/unions/enums,
// `union tagged`) are interned by intern_type, so equal structure already
// means an equal id. Named types (struct, enum, `union Name`, `union Name
// tagged`) get a fresh id each. Was: a structural comparison for every kind.
types_equal :: proc(a, b: TypeId) -> bool {
    if a == b do return true

    ta := get_type(a)
    tb := get_type(b)

    if ta.kind != .Function || tb.kind != .Function do return false // OPUS-5.5

    return type_equal(ta^, tb^)
}


// OPUS-5.6: is the size of this type known yet? A struct, union or enum declared
// further down has no fields while the items above it are being resolved.
is_complete_type :: proc(id: TypeId, depth := 0) -> bool {
    if depth > 64 do return false // a by-value cycle, reported by check_aggregate_cycle
    t := get_type(id)
    #partial switch t.kind {
    case .Struct, .Union:
        fields := aggregate_fields(t)
        for f in fields do if !is_complete_type(f.type, depth + 1) do return false
        return len(fields) > 0
    case .Enum:           return len(t.enumeration.variants) > 0
    case .FixedSizeArray: return is_complete_type(t.fixed_size_array.type, depth + 1)
    }
    return true
}

struct_field_offset :: proc(
    type_id: TypeId,
    field_index: int,
    loc := #caller_location,
) -> int {
    ty := get_type(type_id)

    if ty.kind != .Struct {
        gala_panicf("struct_field_offset called on non-struct type \"%s\" from %v", ty.name, loc)
    }

    if is_generic(type_id) {
        gala_panicf("struct_field_offset called on generic struct \"%s\" from %v", ty.name, loc)
    }

    if field_index < 0 || field_index >= len(ty.structure.fields) {
        gala_panicf("invalid field index %d for struct \"%s\"", field_index, ty.name)
    }

    offset := 0

    for i in 0..<field_index {
        f := ty.structure.fields[i]
        a := type_align(f.type, loc)

        offset = align_up(offset, a)
        offset += type_size(f.type, loc)
    }

    // Align the requested field itself.
    field := ty.structure.fields[field_index]
    return align_up(offset, type_align(field.type, loc))
}


struct_field_index :: proc(type_id: TypeId, name: string) -> (int, bool) {
    ty := get_type(type_id)

    if ty.kind != .Struct do return 0, false
    if is_generic(type_id) do return 0, false

    for f, i in ty.structure.fields {
        if f.name == name {
            return i, true
        }
    }

    return 0, false
}

// 100% claude
struct_field_offset_by_name :: proc(
    type_id: TypeId,
    name: string,
    loc := #caller_location,
) -> (int, bool) {
    index, ok := struct_field_index(type_id, name)
    if !ok do return 0, false

    return struct_field_offset(type_id, index, loc), true
}

is_untyped :: proc(ty: TypeId) -> bool {
    k := get_type(ty).kind
    return is_numeric_untyped(ty) || k == .UntypedStruct || k == .UntypedSelector
}
is_void :: proc(ty: TypeId) -> bool {
    return get_type(ty).kind == .Void
}

// ---- cast / transmute ----

// 100% claude
// Whether the type has a concrete, known size right now. Generic things,
// void, invalid and untyped literals have none. Unions are *not* excluded
// here on purpose: type_size panics on them until they're implemented.
is_sized :: proc(id: TypeId) -> bool {
    if is_generic(id) do return false

    t := get_type(id)
    #partial switch t.kind {
    case .Invalid, .Generic, .Void, .UntypedInteger, .UntypedFloat, .UntypedStruct:
        return false
    case .FixedSizeArray:
        return is_sized(t.fixed_size_array.type)
    case .Struct:
        for f in t.structure.fields {
            if !is_sized(f.type) do return false
        }
    }
    return true
}

// 100% claude
// transmute reinterprets the bits, so all it needs is two sized types of
// exactly the same size. type_size matches the LLVM layout, padding included.
can_transmute_to :: proc(target_id, to_id: TypeId) -> bool {
    if !is_sized(target_id) || !is_sized(to_id) do return false
    return type_size(target_id) == type_size(to_id)
}


// the fields a type has internally, for casting purposes.
// slice and string are {ptr, len}, any is {data, id} (see any_fields)
// ASTRA-6.2 Describe a slice count as u64 in aggregate casts.
cast_fields :: proc(id: TypeId) -> ([]Field, bool) {
    t := get_type(id)
    #partial switch t.kind {
    case .Struct:
        if is_tagged_union(t) do return nil, false
        return t.structure.fields, true
    case .Slice, .String:
        f := make([]Field, 2)
        f[0] = {"ptr", ty_from_name("rawptr")}
        f[1] = {"len", ty_from_name("u64" if t.kind == .Slice else "i64")}
        return f, true
    case .Any:
        return any_fields(), true
    }
    return nil, false
}

// C layout, matching the C backend (void* is 8, anything but f32 is a double).
// ok = false for types that can't be sized here, which rejects the cast
// instead of guessing
type_size_align_active: map[TypeId]struct{}

// ASTRA-6.2 FIX: Reject recursive by-value fields before emitting an incomplete C struct,
check_aggregate_cycle :: proc(root: TypeId, span: Span) {
    seen, active: map[TypeId]bool
    defer delete(seen)
    defer delete(active)
    visit :: proc(id: TypeId, seen, active: ^map[TypeId]bool) -> bool {
        if active^[id] do return true
        if seen^[id] do return false
        seen^[id], active^[id] = true, true
        defer delete_key(active, id)
        t := get_type(id)
        #partial switch t.kind {
        case .FixedSizeArray: return visit(t.fixed_size_array.type, seen, active)
        case .Struct, .Union:
            for f in aggregate_fields(t) { if visit(f.type, seen, active) do return true }
        }
        return false
    }
    if visit(root, &seen, &active) {
        compile_error(span, "Recursive by-value field. Use a pointer to break the cycle.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    }
}

// ASTRA-6.2 Use target pointer layout and a u64 element count for slices.
type_size_align :: proc(id: TypeId) -> (size, align: int, ok: bool) {
    // ASTRA 6.2 FIX: Reject recursive by-value layout instead of overflowing the stack.
    if id in type_size_align_active {
        gala_panic("Recursive by-value type layout.")
    }
    type_size_align_active[id] = {}
    defer delete_key(&type_size_align_active, id)
    t := get_type(id)
    #partial switch t.kind {
    case .Bool, .Byte, .UInt_8, .Int_8:
        return 1, 1, true
    case .UInt16, .Int16:
        return 2, 2, true
    case .UInt32, .Int32, .Rune, .Flt32:
        return 4, 4, true
    case .UInt64, .Int64, .Flt64: // OPUS-5.5: f16 / f8 removed (they were sized 8 here)
        return 8, 8, true
    case .Pointer, .Function:
        return compilation_word_bytes, compilation_word_bytes, true
    case .Slice, .String, .Any:
        return slice_header_size(), 8, true

    case .Struct:
        // copy the slice header: nothing here appends to ctx.types, but be safe
        fields := t.structure.fields
        off, max_a := 0, 1
        for f in fields {
            s, a, fok := type_size_align(f.type)
            if !fok do return 0, 0, false
            off = align_up(off, a) + s
            max_a = max(max_a, a)
        }
        return align_up(off, max_a), max_a, true

    case .Union:
        fields := t.union_fields
        sz, max_a := 0, 1
        for f in fields {
            s, a, fok := type_size_align(f.type)
            if !fok do return 0, 0, false
            sz = max(sz, s)
            max_a = max(max_a, a)
        }
        return align_up(sz, max_a), max_a, true

    case .FixedSizeArray:
        s, a, fok := type_size_align(t.fixed_size_array.type)
        if !fok do return 0, 0, false
        return s * cast(int)t.fixed_size_array.size, a, true

    // ASTRA 6.2 FIX: Enums use the layout of their backing type.
    case .Enum:
        return type_size_align(t.enumeration.base)
    }
    return 0, 0, false
}

// any two field-having types can be cast if:
//  - same number of fields
//  - each field casts to the field in the same position
//  - same size and same alignment (the codebase's own layout functions)
can_cast_aggregate :: proc(target_id, to_id: TypeId) -> bool {
    if !is_concrete_type(target_id) || !is_concrete_type(to_id) do return false

    from_fields, ok1 := cast_fields(target_id)
    to_fields, ok2 := cast_fields(to_id)
    if !ok1 || !ok2 do return false
    if len(from_fields) == 0 || len(from_fields) != len(to_fields) do return false

    if type_size(target_id) != type_size(to_id) do return false
    if type_align(target_id) != type_align(to_id) do return false

    for i in 0..<len(from_fields) {
        if !can_cast_to(from_fields[i].type, to_fields[i].type) do return false
    }
    return true
}

can_cast_to :: proc(target_id, to_id: TypeId) -> bool {
    // identity cast. TypeId compare only: type_equal can't handle structs yet
    if target_id == to_id do return true

    target := get_type(target_id)
    to := get_type(to_id)

    // struct / slice / string / any -> same-shaped aggregate
    if _, a := cast_fields(target_id); a {
        if _, b := cast_fields(to_id); b {
            return can_cast_aggregate(target_id, to_id)
        }
    }

    // Integer (incl. untyped int literal) -> integer/float/byte/rune/bool/pointer/enum
    if is_integer(target_id) || target.kind == .UntypedInteger {
        if is_numeric_typed(to_id) {
            return true
        }

        #partial switch to.kind {
        case .Bool, .Pointer, .Enum: // ENUM
            return true
        }

        return false
    }

    // Float (incl. untyped float literal) -> integer/float/byte/rune
    if is_float(target_id) || target.kind == .UntypedFloat {
        return is_numeric_typed(to_id)
    }

    // Pointer -> pointer/integer
    if target.kind == .Pointer {
        return to.kind == .Pointer || is_integer(to_id)
    }

    // Function -> pointer
    if target.kind == .Function {
        return to.kind == .Pointer
    }

    // Byte/Rune -> numeric/bool
    if is_byte_like(target_id) {
        return is_numeric_typed(to_id) || to.kind == .Bool
    }

    // Bool -> integer/byte/rune
    if target.kind == .Bool {
        return is_integer(to_id) || is_byte_like(to_id)
    }

    // Enum -> integer/byte/rune  ENUM
    if target.kind == .Enum {
        return is_integer(to_id) || is_byte_like(to_id)
    }

    // Union, FixedSizeArray, Void, UntypedStruct, Invalid
    return false
}

// 100% claude
is_array_type :: proc(t: TypeId) -> bool {
    #partial switch get_type(t).kind {
    case .FixedSizeArray, .Slice, .String:
        return true
    }
    return false
}
is_pointer :: proc(id: TypeId) -> bool {
    return get_type(id).kind == .Pointer
}

// A `rawptr` is Pointer{ptr=void_type()} — treat it like C's `void*`: it's
// compatible with any other pointer type in either direction.
is_void_pointer :: proc(id: TypeId) -> bool {
    t := get_type(id)
    return t.kind == .Pointer && get_type(t.ptr).kind == .Void
}
// 100% claude
// A type is concrete when it is fully known at compile time: nothing in it
// is (or depends on) a generic placeholder like `$T`. Used to reject things
// such as `any_as(v, $T)` / `type_id($T)` before they reach lowering, where
// there is no real type to compare against or emit an id for.
//
// Not concrete:
//   - .Generic itself
//   - a generic struct template (`Box` with $T fields)
//   - a generic function type
//   - any pointer / slice / array / function / struct instance that
//     contains one of the above
//   - .Invalid, and the untyped literal kinds (.UntypedInteger,
//     .UntypedFloat): they have no runtime type, so there is
//     no type id to ask for. A literal has to be given a type first.
is_concrete_type :: proc(id: TypeId) -> bool {
    ty := get_type(id)

    #partial switch ty.kind {
    case .Generic:
        return false

    case .Pointer:
        // rawptr is Pointer{ptr = void}, and void is concrete
        return is_concrete_type(ty.ptr)

    case .Slice:
        return is_concrete_type(ty.slice.type)

    case .FixedSizeArray:
        return is_concrete_type(ty.fixed_size_array.type)


    case .Struct:
        if is_generic(id) do return false
        return true
    case .Function:
        return !is_generic(id)

    case .Union:
        // Named unions may be recursive and can carry unused type arguments.
        if ty.name != "" do return !is_generic(id)
        for f in ty.union_fields {
            if !is_concrete_type(f.type) do return false
        }
        return true

    case .UInt64, .UInt32, .UInt16, .UInt_8,
         .Int64, .Int32, .Int16, .Int_8,
         .Flt64, .Flt32, // OPUS-5.5: f16 / f8 removed
         .Rune, .Byte, .Bool, .String, .Any, .Void,
         .Enum: // ENUM: never generic, base is always a concrete integer

        return true

    case:
        // .Invalid, .UntypedInteger, .UntypedFloat
        return false
    }

    panic("impl")
}
// fix recursive types
is_generic :: proc(id: TypeId) -> bool {
    visited := make(map[TypeId]struct{}, context.temp_allocator)
    return is_generic_visit(id, &visited)
}

is_generic_visit :: proc(id: TypeId, visited: ^map[TypeId]struct{}) -> bool {
    if id in visited^ do return false   // already explored (or in progress) on this query
    visited^[id] = {}

    t := get_type(id)
    #partial switch t.kind {
    case .Generic: return true
    case .Function:
        // ASTRA-6.2 FIX: A function template can have unused explicit type parameters,
        if t.fn.is_generic do return true
        for a in t.fn.args { if is_generic_visit(a.ty, visited) do return true }
        if is_generic_visit(t.fn.ret_ty, visited) do return true
        if t.fn.is_variadic do if is_generic_visit(t.fn.variadic_ty, visited) do return true
    case .Slice:          return is_generic_visit(t.slice.type, visited)
    case .FixedSizeArray: return is_generic_visit(t.fixed_size_array.type, visited)
    case .Results:
        for part in t.results do if is_generic_visit(part, visited) do return true
    case .Struct, .Union:
        // A parameter can affect identity even when absent from the fields.
        if t.structure.is_generic do return true
        for arg in t.structure.args {
            if is_generic_visit(arg, visited) do return true
        }
        for f in aggregate_fields(t) {
            if is_generic_visit(f.type, visited) do return true
        }
    case .Pointer: return is_generic_visit(t.ptr, visited)
    }
    return false
}
is_bool :: proc(id: TypeId) -> bool {
    return get_type(id).kind == .Bool
}

// ints, bytes/runes, and untyped int literals (what % & | ^ << >> accept)
is_integral :: proc(id: TypeId) -> bool {
    return is_integer(id) || is_byte_like(id) || get_type(id).kind == .UntypedInteger
}

can_equal :: proc(id: TypeId) -> bool {
    if is_numeric(id) do return true
    #partial switch get_type(id).kind {
    case .Bool, .Pointer, .Function, .String, .Enum: return true // ENUM
    }
    return false
}

// strings left out on purpose, add them if you want lexicographic ordering
can_order :: proc(id: TypeId) -> bool {
    // OPUS-5.6: pointers removed, they only compare with == and != (can_equal)
    return is_numeric(id) || is_enum(id) // ENUM
}

// single-operand check; unify_binop still has to match the two sides
// no pointer arithmetic: pointers only get == and != (via can_equal)
// OPUS-5.6: was also < <= > >=. For address arithmetic cast to usize and back.
// enums likewise: comparisons only, cast to an integer for arithmetic
can_binop :: proc(id: TypeId, op: BinopKind) -> bool {
    switch op {
    case .Addition, .Subtraction, .Multiply, .Divide:
        return is_numeric(id)
    case .Modulo, .BitAnd, .BitOr, .BitXor, .ShiftLeft, .ShiftRight:
        return is_integral(id)
    case .Equal, .NotEqual:
        return can_equal(id)
    case .Less, .LessEqual, .Greater, .GreaterEqual:
        return can_order(id)
    case .LogicalAnd, .LogicalOr:
        return is_bool(id)
    }
    return false
}

can_negate :: proc(id: TypeId) -> bool {
    return is_integer_signed(id) || is_float(id) || is_numeric_untyped(id)
}

can_logical_not :: proc(id: TypeId) -> bool {
    return is_bool(id)
}

// ---- indexing ----

// fixed arrays and slices only, for now
can_be_indexed :: proc(id: TypeId) -> bool {
    #partial switch get_type(id).kind {
    case .FixedSizeArray, .Slice, .String: return true
    }
    return false
}

// includes untyped ints so `arr[0]` works
is_valid_index_type :: proc(id: TypeId) -> bool {
    return is_integral(id)
}

can_index :: proc(base, index: TypeId) -> bool {
    return can_be_indexed(base) && is_valid_index_type(index)
}

index_elem_type :: proc(id: TypeId) -> (TypeId, bool) {
    t := get_type(id)
    #partial switch t.kind {
    case .FixedSizeArray: return t.fixed_size_array.type, true
    case .Slice:          return t.slice.type, true
    }
    return {}, false
}

// ---- pointers ----

// can't deref rawptr, there's no pointee type
can_dereference :: proc(id: TypeId) -> bool {
    return is_pointer(id) && !is_void_pointer(id)
}

deref_type :: proc(id: TypeId) -> (TypeId, bool) {
    if !can_dereference(id) do return {}, false
    return get_type(id).ptr, true
}

// type-level only: void, invalid and untyped literals have no address.
// whether the *expression* is an lvalue is a separate check in the checker
can_reference :: proc(id: TypeId) -> bool {
    #partial switch get_type(id).kind {
    case .Void, .Invalid, .UntypedInteger, .UntypedFloat, .UntypedStruct, .UntypedSelector:
        return false // ASTRA 6.2 FIX: unresolved selectors are not referenceable.
    }
    return true
}
slice_from :: proc(t: TypeId) -> TypeId {
    return intern_type({kind=.Slice, slice = { t } })
}

// Interned kinds only: structural types. Named structs and named enums are
// nominal and get their own fresh TypeId instead (append to ctx.types).
intern_type :: proc(t: Type) -> TypeId {
    assert(t.kind == .Pointer || t.kind == .Void ||
        t.kind == .UntypedInteger || t.kind == .UntypedFloat || t.kind == .UntypedStruct ||
        t.kind == .FixedSizeArray || t.kind == .Slice || t.kind == .String || t.kind == .Any ||
        t.kind == .Results || (t.kind == .Union && t.name == "") || (t.kind == .Struct && t.structure.is_anonymous) ||
        (t.kind == .Enum && t.enumeration.is_anonymous) || t.kind == .UntypedSelector)
    // OPUS-5.6: look only at types with the same hash (was a walk over every
    // type, copying each one, for every number literal)
    ctx := get_ctx()
    // The lookup is copied first: some Odin releases loop over a null pointer when
    // `for .. in m[key]` is written directly and the key isn't in the map.
    bucket := ctx.interned[intern_hash(t)]
    for id in bucket {
        if type_equal(ctx.types[id], t) do return id
    }
    append(&ctx.types, t)
    id := TypeId(len(ctx.types) - 1)
    intern_register(id)
    return id
}

// OPUS-5.6: also called for the built-in types, so intern_type({kind=.Any})
// still finds the built-in `any`, and ^void finds `rawptr`.
intern_register :: proc(id: TypeId) {
    ctx := get_ctx()
    h := intern_hash(ctx.types[id])
    bucket := ctx.interned[h]
    append(&bucket, id)
    ctx.interned[h] = bucket
}

// OPUS-5.6: types that type_equal calls equal must hash the same. It compares
// child types with types_equal: the same id, or two function types with equal
// signatures but different ids. So every function type hashes alike.
@(private="file")
intern_hash :: proc(t: Type) -> u64 {
    mix :: proc(h: ^u64, v: u64) { h^ = (h^ ~ v) * 0x100000001b3 }
    mix_name :: proc(h: ^u64, s: string) {
        for i in 0..<len(s) do mix(h, u64(s[i]))
        mix(h, 256) // ends the name: "ab","c" and "a","bc" differ
    }
    mix_type :: proc(h: ^u64, id: TypeId) {
        mix(h, max(u64) if get_type(id).kind == .Function else u64(id))
    }
    h: u64 = 0xcbf29ce484222325
    mix(&h, u64(t.kind))
    #partial switch t.kind {
    case .Pointer: mix_type(&h, t.ptr)
    case .Slice:   mix_type(&h, t.slice.type)
    case .FixedSizeArray:
        mix_type(&h, t.fixed_size_array.type)
        mix(&h, u64(t.fixed_size_array.size))
    case .Results:
        for part in t.results do mix_type(&h, part)
    case .Struct:
        for f in t.structure.fields { mix_name(&h, f.name); mix_type(&h, f.type) }
    case .Union:
        for f in t.union_fields { mix_name(&h, f.name); mix_type(&h, f.type) }
    case .Enum:
        mix_type(&h, t.enumeration.base)
        for v in t.enumeration.variants { mix_name(&h, v.name); mix(&h, u64(v.value)) }
    }
    return h
}


// '$' cannot occur inside a Gala identifier. Only the parser creates this field.
TAGGED_STORAGE :: "$payload"
TAGGED_DISCRIMINANT :: "$discriminant" // OPUS-5.5: was spelled out in the parser

// OPUS-5.5: named (`union Name tagged`) or anonymous (`union tagged { ... }`);
// was named only. `$` can't start a field name in source, so no user struct
// has this shape.
is_tagged_union :: proc(t: ^Type) -> bool {
    return t.kind == .Struct && // OPUS-5.5
           len(t.structure.fields) == 2 && t.structure.fields[1].name == TAGGED_STORAGE
}
