// 100% ai
package main

import "core:fmt"
import "core:path/filepath"
import "core:strconv"
import "core:strings"
// OPUS-5.5: `import "core:os"` removed with report_unchecked_variant_reads

// ===========================================================================
// IR ids
// ===========================================================================

IRTypeId   :: distinct u32
IRFnId     :: distinct u32
IRGlobalId :: distinct u32
IRLocalId  :: distinct u32
IRLoopId   :: distinct u32

// ===========================================================================
// IR types: lowered, monomorphic, LLVM-shaped
// ===========================================================================

IRType :: union {
    IRVoid, IRBool, IRInt, IRFloat, IRPtr, IRStruct, IRBlob, IRArray, IRFnType,
}
IRVoid   :: struct {}
IRBool   :: struct {} // i1 in registers, i8 in memory
IRInt    :: struct { bits: u8 } // signedness lives in the ops
IRFloat  :: struct { bits: u8 }
IRPtr    :: struct {}
IRStruct :: struct { name: string, fields: []IRTypeId }
IRBlob   :: struct { size, align: u32 }
IRArray  :: struct { elem: IRTypeId, count: u64 }
// `variadic` is only set for C-convention fns (C `...`): extra args follow
// `params`, typed by the call site. Gala variadics are a plain trailing slice
// param, so they never set it.
IRFnType :: struct { params: []IRTypeId, ret: IRTypeId, variadic: bool }

// table entries refer to each other by table index, not IRTypeId
IRTypeField :: struct { name: string, type: u64, offset: u64 }
// IRTypeField / IRTypeInfo: add `ir`
IRTypeInfo :: struct {
    name:   string,
    kind:   u32,
    size:   u64,
    elem:   u64,
    count:  u64,
    fields: []IRTypeField,
    ir:     IRTypeId, // lowered type, so the C backend can use sizeof/offsetof
}

CallConv :: enum { Gala, C }
Linkage  :: enum { Internal, External, LinkOnceOdr }

// ===========================================================================
// IR expressions
// ===========================================================================

IRExpr :: struct {
    type: IRTypeId,
    kind: IRExprKind,
}

IRTypeInfoRef :: struct { index: ^IRExpr }
IRExprKind :: union {
    IRIntLit, IRFloatLit, IRBoolLit, IRStrLit, IRNullPtr, IRZero,
    IRLocalRef, IRGlobalRef, IRFnRef,
    IRDeref, IRField, IRIndex, IRAddrOf,
    IRUnary, IRBinary, IRLogical, IRPtrOffset, IRConvert,
    IRSelect, // OPUS-5.5: `c ? a : b`
    IRAggregate, IRCall,
    IRSeq, IRTypeInfoRef
}

IRIntLit    :: struct { value: u64 }
IRFloatLit  :: struct { value: f64 }
IRBoolLit   :: struct { value: bool }
IRStrLit    :: struct { bytes: string }
IRNullPtr   :: struct {}
IRZero      :: struct {} // zeroinitializer of the expr's type
IRLocalRef  :: struct { id: IRLocalId }
IRGlobalRef :: struct { id: IRGlobalId }
IRFnRef     :: struct { id: IRFnId }
IRDeref     :: struct { ptr: ^IRExpr }
IRField     :: struct { base: ^IRExpr, index: u32 }
IRIndex     :: struct { base, index: ^IRExpr }
IRAddrOf    :: struct { place: ^IRExpr }

IRUnOp :: enum { Neg, FNeg, Not, BitNot }
IRUnary :: struct { op: IRUnOp, operand: ^IRExpr }

IRBinOp :: enum {
    Add, Sub, Mul,
    FAdd, FSub, FMul, FDiv,
    SDiv, UDiv, SRem, URem,
    And, Or, Xor, Shl, AShr, LShr,
    Eq, Ne, SLt, SLe, SGt, SGe, ULt, ULe, UGt, UGe,
    FEq, FNe, FLt, FLe, FGt, FGe,
    // ASTRA-6.2 FIX: Keep string comparisons distinct from scalar equality,
    StrEq, StrNe,
}
IRBinary :: struct { op: IRBinOp, lhs, rhs: ^IRExpr }

IRLogical   :: struct { is_and: bool, lhs, rhs: ^IRExpr }
// OPUS-5.5: `cond ? then_value : else_value`; only the chosen side runs
IRSelect    :: struct { cond, then_value, else_value: ^IRExpr }
// result = ptr + index * sizeof(elem)
// OPUS-5.6: only made for elements of slices and strings; `subtract` removed
IRPtrOffset :: struct { ptr, index: ^IRExpr, elem: IRTypeId }
IRConvKind :: enum {
    Trunc, ZExt, SExt,
    FPTrunc, FPExt, FPToSI, FPToUI, SIToFP, UIToFP,
    PtrToInt, IntToPtr, IntToBool, Bitcast,
}
IRConvert :: struct { kind: IRConvKind, operand: ^IRExpr }

IRAggregate :: struct { elems: []IRExpr }
IRCall :: struct {
    // ASTRA-6.2 FIX: Retain the fixed prefix for indirect C varargs prototypes,
    c_variadic_fixed: Maybe(int),
    direct:   Maybe(IRFnId),
    indirect: ^IRExpr,
    args:     []IRExpr,
}
// run stmts, then yield value
IRSeq :: struct { stmts: []IRStmt, value: ^IRExpr }

// ===========================================================================
// IR statements
// ===========================================================================

IRStmt :: union {
    IRLet, IRAssign, IRExprStmt, IRReturn, IRIf, IRLoop, IRBreak, IRContinue,
    // ASTRA-6.2 Mark the exit of a named conditional or switch.
    IRBranchEnd,
    IRPanic, // OPUS-5.5
}
IRLet      :: struct { source: Span, local: IRLocalId, init: Maybe(IRExpr) }
IRAssign   :: struct { source: Span, target: ^IRExpr, value: IRExpr }
IRExprStmt :: struct { source: Span, expr: IRExpr }
IRReturn   :: struct { source: Span, value: Maybe(IRExpr) }
IRIf       :: struct { source: Span, cond: IRExpr, then_body, else_body: []IRStmt }
// `continue` jumps to `step`. `cond` is nil for an infinite loop
IRLoop     :: struct { source: Span, id: IRLoopId, cond: Maybe(IRExpr), body, step: []IRStmt }
// ASTRA-6.2 A non-loop break shares the backend exit-label namespace.
IRBranchEnd :: struct { source: Span, id: IRLoopId }
IRBreak    :: struct { source: Span, loop: IRLoopId }
IRContinue :: struct { source: Span, loop: IRLoopId }
// OPUS-5.5: print `message` and a newline to stderr, then exit with status 1.
// Needs nothing from core/, so the compiler can use it for its own runtime checks.
IRPanic    :: struct { source: Span, message: string }

// ===========================================================================
// IR items
// ===========================================================================

IRLocal :: struct {
    name: string,
    type: IRTypeId,
}

IRFunction :: struct {
    source:    Span,
    name:      string,
    symbol:    string,
    mod:       ModId,
    type:      IRTypeId, // IRFnType
    call_conv: CallConv,
    linkage:   Linkage,
    locals:    [dynamic]IRLocal, // params first (a gala variadic is the last param)
    body:      Maybe([]IRStmt),  // nil = declaration only
}

IRGlobal :: struct {
    name, symbol: string,
    mod:     ModId,
    type:    IRTypeId,
    linkage: Linkage,
    init:    Maybe(IRExpr),
}

IRProgram :: struct {
    types:      [dynamic]IRType,
    type_info:  [dynamic]IRTypeInfo,
    fns:        [dynamic]IRFunction,
    globals:    [dynamic]IRGlobal,
    type_info_ty, type_field_ty: IRTypeId,
}

// ===========================================================================
// Lowerer state
// ===========================================================================

// a generic instance clone: which fn type it has, and where it came from
InstInfo :: struct {
    ty:       TypeId,
    key:      int,
    template: TypeId,
}

PendingLambda :: struct {
    id:    IRFnId,
    block: Block,
    fty:   TypeId,
    mod:   ModId,
}

// ASTRA-6.2 Lower pointer slices to the native descriptor and use the unsigned element count.
Lowerer :: struct {
    c:    ^Context,
    prog: IRProgram,

    type_cache:   map[TypeId]IRTypeId,
    fn_cache:     map[ItemId]IRFnId,
    global_cache: map[ItemId]IRGlobalId,
    obj_items:    map[ObjId]ItemId,
    inst_info:    map[ItemId]InstInfo, // cloned instance item -> info
    symbols:      map[string]struct{}, // uniqueness guard for mangling
    lambdas:      [dynamic]PendingLambda,
    n_lambdas:    int,

    t_void, t_bool, t_i8, t_i16, t_i32, t_i64, t_f32, t_f64, t_ptr: IRTypeId,
    t_slice: IRTypeId, // { ptr, u64 count } (string shares the IR layout)
    t_any:   IRTypeId, // { ptr, i64 }: payload pointer + runtime type id
    // Lowerer
    type_index_of: map[TypeId]u64,
    type_queue:    [dynamic]TypeId,
    init_fn:   Maybe(IRFnId),
    init_body: [dynamic]IRStmt,
    // OPUS-5.5: unchecked_variant_reads and ALLOW_UNCHECKED_VARIANT_READS removed;
    // the gate is in the type checker now (typecheck.odin)
}

get_init_fn :: proc(l: ^Lowerer) -> IRFnId {
    if id, ok := l.init_fn.?; ok do return id
    fty := add_ir_type(l, IRFnType{ret = l.t_void})
    append(&l.prog.fns, IRFunction{
        name = "$init_globals", symbol = unique_symbol(l, "gala_init_globals"),
        // ASTRA-6.2 FIX: Keep startup routines private to each compiled unit,
        type = fty, call_conv = .Gala, linkage = .Internal,
    })
    id := IRFnId(len(l.prog.fns) - 1)
    l.init_fn = id
    return id
}

// ASTRA-6.2 Each lowering pass maps checked statement IDs to function-local jump destinations.

FnBuilder :: struct {
    source:    Span, // enclosing statement, also used for its generated temporaries
    l:         ^Lowerer,
    fn:        IRFnId,
    mod:       ModId,
    ret_gt:    TypeId,   // declared return type, for boxing `return x` into any
    arg_names: []string, // params are locals 0..n-1, matched to Argument objects by name
    local_of:  map[ObjId]IRLocalId,
    out:       ^[dynamic]IRStmt,
    targets:   map[StmtId]IRLoopId,
    n_loops:   u32,
    is_global: bool,
    n_calls:   int, // OPUS-5.6: calls lowered so far, see Operand
}

// ===========================================================================
// Entry point
// ===========================================================================

// Lowers every non-generic item of every module. Generic templates are skipped;
// their instances are plain FnDecs in the template's module AST, so they come
// through the normal path. LLVM drops what's unused.
// OPUS-5.6: it can since plain functions are .Internal (see declare_item).
lower_program :: proc(c: ^Context, units: []ModuleUnit) -> IRProgram {
    l: Lowerer
    init_lowerer(&l, c)

    // pass 1: declare everything (so any body can reference any fn)
    for u in units {
        for id in u.ast.items[:] do declare_item(&l, u.mod, id)
    }
    // pass 2: bodies
    for u in units {
        for id in u.ast.items[:] do lower_item(&l, u.mod, id)
    }
    // lambdas are discovered inside bodies. lowering one may discover more
    for len(l.lambdas) > 0 {
        p := pop(&l.lambdas)
        lower_lambda_body(&l, p)
    }
    if id, ok := l.init_fn.?; ok do l.prog.fns[id].body = l.init_body[:]
    build_type_table(&l)
    // OPUS-5.5: the gate on `a := u.name` moved to the type checker
    // (ALLOW_UNCHECKED_VARIANT_READS in typecheck.odin); lowering reports nothing.
    return l.prog
}

init_lowerer :: proc(l: ^Lowerer, c: ^Context) {
    l.c = c
    for iid, oid in c.item_objects do l.obj_items[oid] = iid

    for tid, tmpl in c.fn_templates {
        for inst, i in tmpl.instances {
            if !inst.resolved {
                gala_panicf("generic instance {} of template {} was never resolved", i, tid)
            }
            l.inst_info[inst.resolved_item] = InstInfo{ty = inst.ty_id, key = i, template = tid}
        }
    }

    l.t_void = add_ir_type(l, IRVoid{})
    l.t_bool = add_ir_type(l, IRBool{})
    l.t_i8   = add_ir_type(l, IRInt{8})
    l.t_i16  = add_ir_type(l, IRInt{16})
    l.t_i32  = add_ir_type(l, IRInt{32})
    l.t_i64  = add_ir_type(l, IRInt{64})
    l.t_f32  = add_ir_type(l, IRFloat{32})
    l.t_f64  = add_ir_type(l, IRFloat{64})
    l.t_ptr  = add_ir_type(l, IRPtr{})

    fields := make([]IRTypeId, 2)
    fields[0], fields[1] = l.t_ptr, l.t_i64
    l.t_slice = add_ir_type(l, IRStruct{name = "slice", fields = fields})
    l.t_any   = add_ir_type(l, IRStruct{name = "any",   fields = fields})
    l.prog.type_info_ty  = lower_type(l, ty_from_name("TypeInfo"))
    l.prog.type_field_ty = lower_type(l, ty_from_name("TypeField"))
}

add_ir_type :: proc(l: ^Lowerer, t: IRType) -> IRTypeId {
    append(&l.prog.types, t)
    return IRTypeId(len(l.prog.types) - 1)
}

// ===========================================================================
// Type lowering
// ===========================================================================

lower_type :: proc(l: ^Lowerer, tid: TypeId) -> IRTypeId {
    if cached, ok := l.type_cache[tid]; ok do return cached
    t := get_type(tid)
    r: IRTypeId

    #partial switch t.kind {
    case .Generic:
        gala_panicf("generic type \"%s\" reached lowering (instances should be concrete)", t.name)

    case .Void:                         r = l.t_void
    case .Bool:                         r = l.t_bool
    case .UInt64, .Int64:               r = l.t_i64
    case .UInt32, .Int32:               r = l.t_i32
    case .UInt16, .Int16:               r = l.t_i16
    case .UInt_8, .Int_8, .Byte, .Rune: r = l.t_i8
    case .Flt64:                        r = l.t_f64
    case .Flt32:                        r = l.t_f32
    case .Pointer, .Function:           r = l.t_ptr
    case .Slice, .String:               r = l.t_slice
    case .Any:                          r = l.t_any

    // checker should've defaulted these
    case .UntypedInteger:               r = l.t_i64
    case .UntypedFloat:                 r = l.t_f64

    case .FixedSizeArray:
        elem := lower_type(l, t.fixed_size_array.type)
        r = add_ir_type(l, IRArray{elem = elem, count = u64(t.fixed_size_array.size)})

    case .Results:
        // Only the backend needs a single C return object.
        slots := make([]IRTypeId, len(t.results))
        for part, i in t.results do slots[i] = lower_type(l, part)
        r = add_ir_type(l, IRStruct{fields=slots})
    case .Struct:
        // reserve first so self-referential structs (through pointers) resolve
        r = add_ir_type(l, IRStruct{name = t.name})
        l.type_cache[tid] = r
        fields := make([]IRTypeId, len(t.structure.fields))
        for f, i in t.structure.fields do fields[i] = lower_type(l, f.type)
        l.prog.types[r] = IRStruct{name = t.name, fields = fields}
        return r

    case .Union:
        r = add_ir_type(l, IRBlob{size = u32(type_size(tid)), align = u32(type_align(tid))})

    case .Enum: r = lower_type(l, t.enumeration.base)
    case:
        gala_panic("lower_type: unexpected kind", t.kind)
    }

    l.type_cache[tid] = r
    return r
}
// what an enum is at runtime: its base integer type
repr_type :: proc(t: TypeId) -> TypeId {
    if b, ok := enum_base(t); ok do return b
    return t
}

// Enum values already have the bit pattern of their backing type.
enum_const :: proc(ty: IRTypeId, v: i64) -> IRExpr {
    return int_lit(ty, u64(v))
}

// Variadics depend on the calling convention:
//   Gala: the variadic is one extra trailing param of type effective_variadic_ty
//         (a slice of the variadic type)
//   C:    no extra param, the IR fn type is marked variadic and call sites
//         pass the extra args as they are
lower_fn_type :: proc(l: ^Lowerer, tid: TypeId, cc: CallConv = .Gala) -> IRTypeId {
    t := get_type(tid)
    gala_variadic := t.fn.is_variadic && cc == .Gala

    n_fixed := len(t.fn.args)
    n := n_fixed + len(t.fn.default_args)
    if gala_variadic do n += 1
    params := make([]IRTypeId, n)
    for a, i in t.fn.args do params[i] = lower_type(l, a.ty)
    for d, i in t.fn.default_args do params[n_fixed + i] = lower_type(l, d.ty)
    if gala_variadic do params[n - 1] = lower_type(l, t.fn.effective_variadic_ty)

    return add_ir_type(l, IRFnType{
        params   = params,
        ret      = lower_type(l, t.fn.ret_ty),
        variadic = t.fn.is_variadic && cc == .C,
    })
}

// params first: the fixed args, then the defaults, then (Gala only) the variadic slice
add_param_locals :: proc(l: ^Lowerer, fn: ^IRFunction, fty: TypeId, cc: CallConv) {
    t := get_type(fty)
    for a in t.fn.args {
        append(&fn.locals, IRLocal{name = a.name, type = lower_type(l, a.ty)})
    }
    for d in t.fn.default_args {
        append(&fn.locals, IRLocal{name = d.name, type = lower_type(l, d.ty)})
    }
    if t.fn.is_variadic && cc == .Gala {
        append(&fn.locals, IRLocal{
            name = t.fn.variadic_name,
            type = lower_type(l, t.fn.effective_variadic_ty),
        })
    }
}

// bodies are always Gala-convention, so a variadic is the last param (a slice)
lower_fn_body :: proc(l: ^Lowerer, fid: IRFnId, mod: ModId, block: Block, fty: TypeId) {
    ft := get_type(fty)
    n_fixed := len(ft.fn.args)
    n := n_fixed + len(ft.fn.default_args)
    if ft.fn.is_variadic do n += 1
    names := make([]string, n)
    for a, i in ft.fn.args do names[i] = a.name
    for d, i in ft.fn.default_args do names[n_fixed + i] = d.name
    if ft.fn.is_variadic do names[n - 1] = ft.fn.variadic_name

    body: [dynamic]IRStmt
    fb := FnBuilder{l = l, fn = fid, mod = mod, ret_gt = ft.fn.ret_ty, arg_names = names, out = &body}
    lower_block(&fb, block)
    l.prog.fns[fid].body = body[:]
}

// OPUS-5.6: Gala evaluates operands left to right. C doesn't promise any order
// for call arguments, initialisers or most operators (gcc runs f(a(), b())
// right to left, clang left to right), so when a call is involved the operands
// before it go into temporaries first. Without calls the order can't be seen
// and the expression stays as it is.
//
//   ops := make([]Operand, n)
//   operand_begin(fb, &ops[i]); operand_end(fb, &ops[i], lower_expr(..))
//   sequence_operands(fb, ops)   // then use ops[i].value
Operand :: struct {
    value: IRExpr,
    stmts: [dynamic]IRStmt,  // statements the value needs run first
    calls: bool,             // evaluating it calls something
    outer: ^[dynamic]IRStmt,
    before: int,
}

operand_begin :: proc(fb: ^FnBuilder, op: ^Operand) {
    op.outer, op.before = fb.out, fb.n_calls
    fb.out = &op.stmts
}

operand_end :: proc(fb: ^FnBuilder, op: ^Operand, value: IRExpr) {
    fb.out = op.outer
    op.value = value
    op.calls = fb.n_calls != op.before
}

sequence_operands :: proc(fb: ^FnBuilder, ops: []Operand) {
    last_call := -1
    for op, i in ops do if op.calls do last_call = i
    later := false // is anything after the last call able to notice it?
    for op in ops[last_call + 1:] do if !ir_is_constant(op.value) do later = true

    for &op, i in ops {
        for s in op.stmts do emit(fb, s)
        if i > last_call || (i == last_call && !later) || ir_is_constant(op.value) do continue
        op.value = spill(fb, op.value)
    }
}

spill :: proc(fb: ^FnBuilder, e: IRExpr) -> IRExpr {
    tmp := new_local(fb, "$arg", e.type)
    emit(fb, IRLet{source = fb.source, local = tmp, init = e})
    return IRExpr{e.type, IRLocalRef{tmp}}
}

ir_is_constant :: proc(e: IRExpr) -> bool {
    #partial switch _ in e.kind {
    case IRIntLit, IRFloatLit, IRBoolLit, IRStrLit, IRNullPtr, IRZero, IRFnRef: return true
    }
    return false
}

// OPUS-5.6: the same place, with its address worked out now: a later call can't
// change which element or field it names. A plain variable needs nothing.
pin_place :: proc(fb: ^FnBuilder, place: IRExpr) -> IRExpr {
    #partial switch _ in place.kind {
    case IRLocalRef, IRGlobalRef: return place
    }
    address := spill(fb, IRExpr{fb.l.t_ptr, IRAddrOf{new_expr_from(place)}})
    return IRExpr{place.type, IRDeref{new_expr_from(address)}}
}

// OPUS-5.6: values for consecutive slots, evaluated left to right
lower_exprs_to :: proc(fb: ^FnBuilder, ids: []ExprId, to_gt: TypeId) -> []IRExpr {
    ops := make([]Operand, len(ids))
    for id, i in ids {
        operand_begin(fb, &ops[i])
        operand_end(fb, &ops[i], lower_expr_to(fb, id, to_gt))
    }
    sequence_operands(fb, ops)
    out := make([]IRExpr, len(ids))
    for op, i in ops do out[i] = op.value
    return out
}

lower_call :: proc(fb: ^FnBuilder, id: ExprId, call: FnCall, ty: IRTypeId) -> IRExpr {
    l := fb.l
    defer fb.n_calls += 1 // OPUS-5.6
    callee_op: Operand    // OPUS-5.6: an indirect callee is evaluated before the arguments
    out := IRCall{}
    callee_fty: TypeId

    if inst, ok := l.c.call_instances[id]; ok {
        // generic call: go straight to the instance's cloned item
        tmpl := l.c.fn_templates[inst.template]
        item := tmpl.instances[inst.instance_key].resolved_item
        fid, declared := l.fn_cache[item]
        if !declared {
            gala_panicf("generic instance {} of {} wasn't declared (is the clone in its module's ast.items?)",
                inst.instance_key, inst.template)
        }
        out.direct = fid
        callee_fty = tmpl.instances[inst.instance_key].ty_id
    } else {
        callee_fty = ir_expr_ty(l, call.target)
        operand_begin(fb, &callee_op) // OPUS-5.6
        callee := lower_expr(fb, call.target)
        operand_end(fb, &callee_op, callee) // OPUS-5.6
        if ref, is_fn := callee.kind.(IRFnRef); is_fn do out.direct = ref.id
        // OPUS-5.6: out.indirect is set below, once the operands are in order
    }

    // the callee's convention decides how variadics are passed. function
    // pointers are always Gala
    // ASTRA-6.2 FIX: An indirect extern call still uses the C variadic ABI,
    cc := CallConv.C if get_type(callee_fty).fn.is_extern else CallConv.Gala
    if fid, is_direct := out.direct.(IRFnId); is_direct do cc = l.prog.fns[fid].call_conv

    ft := get_type(callee_fty).fn
    m := match_call_args(id, call, ft)

    // OPUS-5.6: each argument is an Operand (was appended to `args` directly)
    n_extra := 0
    if ft.is_variadic do n_extra = 1 if cc == .Gala else len(m.variadic)
    ops := make([]Operand, 1 + len(m.fixed) + len(m.defaults) + n_extra)
    ops[0] = callee_op
    n := 1
    for ci, i in m.fixed {
        operand_begin(fb, &ops[n])
        operand_end(fb, &ops[n], lower_expr_to(fb, call.args[ci].expr, ft.args[i].ty)) // OPUS-5.6: was appended to args
        n += 1
    }
    // an omitted default (-1) is lowered right here from its declaration's expression
    for ci, i in m.defaults {
        d := ft.default_args[i]
        src := d.expr if ci == -1 else call.args[ci].expr
        operand_begin(fb, &ops[n])
        operand_end(fb, &ops[n], lower_expr_to(fb, src, d.ty)) // OPUS-5.6: was appended to args
        n += 1
    }

    if ft.is_variadic {
        extra := make([]ExprId, len(m.variadic))
        for ci, i in m.variadic do extra[i] = call.args[ci].expr

        if cc == .Gala {
            operand_begin(fb, &ops[n])
            operand_end(fb, &ops[n], lower_variadic_pack(fb, ft.effective_variadic_ty, extra)) // OPUS-5.6: was appended to args
            n += 1
        } else {
            // ASTRA-6.2 FIX: C indirect calls need an ellipsis after their fixed parameters,
            out.c_variadic_fixed = len(ft.args)
            for ex in extra { // OPUS-5.6: each one is an Operand
                operand_begin(fb, &ops[n])
                operand_end(fb, &ops[n], lower_c_vararg(fb, ex))
                n += 1
            }
        }
    }
    // OPUS-5.6: a direct call has no callee value to evaluate
    if _, is_direct := out.direct.(IRFnId); is_direct do ops[0].value = IRExpr{l.t_ptr, IRNullPtr{}}
    sequence_operands(fb, ops)
    if _, is_direct := out.direct.(IRFnId); !is_direct do out.indirect = new_expr_from(ops[0].value)
    args := make([]IRExpr, len(ops) - 1)
    for op, i in ops[1:] do args[i] = op.value
    out.args = args
    return IRExpr{ty, out}
}
// ===========================================================================
// Type table
// ===========================================================================

// Every runtime type id is an index into the type table. Ids only ever come
// from box_any / type_id, so registering lazily there (plus the children of
// each entry, see build_type_table) covers everything type_info() can reach.
type_index :: proc(l: ^Lowerer, given: TypeId) -> u64 { // OPUS-5.5: was `tid: TypeId`
    tid := type_identity(given) // OPUS-5.5: equal function types share one table entry and id
    if i, ok := l.type_index_of[tid]; ok do return i
    i := u64(len(l.type_queue))
    l.type_index_of[tid] = i
    append(&l.type_queue, tid)
    return i
}

// OPUS-5.5: Gala sees these as the built-in enum TypeKind (TypeInfo.kind),
// built from this list in main.odin, so there is nothing to keep in sync.
TypeInfoKind :: enum u32 {
    Other   = 0,
    Int     = 1,
    UInt    = 2,
    Float   = 3,
    Bool    = 4,
    Byte    = 5,
    Rune    = 6,
    String  = 7,
    Pointer = 8,
    Any     = 9,
    Struct  = 10,
    Union   = 11,
    Array   = 12,
    Slice   = 13,
    Enum     = 14,
    Function = 15,
    TaggedUnion = 16, // OPUS-5.5: `union Name tagged`; was reported as its hidden Struct
}

// OPUS-5.5: TypeInfo.kind for a type. Same as kind_const, except that a tagged
// union (a Struct inside the compiler) is reported as TaggedUnion.
info_kind :: proc(tid: TypeId) -> u32 {
    t := get_type(tid)
    if is_tagged_union(t) do return u32(TypeInfoKind.TaggedUnion)
    return kind_const(t.kind)
}

kind_const :: proc(k: TypeKind) -> u32 {
    #partial switch k {
    case .Int64, .Int32, .Int16, .Int_8:     return u32(TypeInfoKind.Int)
    case .UInt64, .UInt32, .UInt16, .UInt_8: return u32(TypeInfoKind.UInt)
    case .Flt64, .Flt32:                     return u32(TypeInfoKind.Float) // OPUS-5.5: f16 / f8 removed
    case .Bool:                              return u32(TypeInfoKind.Bool)
    case .Byte:                              return u32(TypeInfoKind.Byte)
    case .Rune:                              return u32(TypeInfoKind.Rune)
    case .String:                            return u32(TypeInfoKind.String)
    case .Pointer:                           return u32(TypeInfoKind.Pointer)
    case .Any:                               return u32(TypeInfoKind.Any)
    case .Struct:                            return u32(TypeInfoKind.Struct)
    case .Union:                             return u32(TypeInfoKind.Union)
    case .FixedSizeArray:                    return u32(TypeInfoKind.Array)
    case .Slice:                             return u32(TypeInfoKind.Slice)
    // in kind_const, before the final return:
    case .Enum:                              return u32(TypeInfoKind.Enum)
    case .Function:                          return u32(TypeInfoKind.Function)
    }
    return u32(TypeInfoKind.Other) // fns, unions, void
}

// Worklist: building an entry registers its children, which appends to
// type_queue, so the loop keeps going until nothing new shows up. Entry i of
// prog.type_info belongs to type_queue[i].
// ASTRA-6.2 Read pointer and slice sizes from target layout for reflection.
build_type_table :: proc(l: ^Lowerer) {
    for i := 0; i < len(l.type_queue); i += 1 {
        tid := l.type_queue[i]
        t   := get_type(tid)
        info := IRTypeInfo{name = tts(tid), kind = info_kind(tid)} // OPUS-5.5: was kind_const(t.kind)

        #partial switch t.kind {
        case .Void:
            info.size = 0

        case .Function:
            info.size = u64(type_size(tid))

        case .Pointer:
            info.size = u64(type_size(tid))
            info.elem = type_index(l, t.ptr)

        case .Slice:
            info.size = u64(type_size(tid))
            info.elem = type_index(l, t.slice.type)

        case .FixedSizeArray:
            info.size  = u64(type_size(tid))
            info.elem  = type_index(l, t.fixed_size_array.type)
            info.count = u64(t.fixed_size_array.size)

        case .Struct, .Union, .Enum:
            info.size = u64(type_size(tid))

            if t.kind == .Enum {
                info.elem = type_index(l, t.enumeration.base)
            } else if is_tagged_union(t) {
                info.elem = type_index(l, t.structure.fields[0].type)
            }

            rows := reflection_fields(tid)
            info.fields = make([]IRTypeField, len(rows))

            for row, j in rows {
                info.fields[j] = IRTypeField{
                    name = row.name,
                    type = type_index(l, row.ty),
                    offset = u64(row.offset),
                }
            }

            delete(rows)

        case .Generic, .Invalid, .UntypedInteger, .UntypedFloat, .UntypedStruct:
            gala_panicf("type \"%s\" reached the type table (not concrete)", tts(tid))

        case:
            info.size = u64(type_size(tid)) // scalars, string, any
        }
        info.ir = lower_type(l, tid)
        append(&l.prog.type_info, info)
    }
}

// ===========================================================================
// Naming
// ===========================================================================

sanitize :: proc(s: string) -> string {
    sb := strings.builder_make()
    for ch in s {
        switch {
        case ch >= 'a' && ch <= 'z', ch >= 'A' && ch <= 'Z', ch >= '0' && ch <= '9', ch == '_':
            strings.write_rune(&sb, ch)
        case ch == '^': strings.write_string(&sb, "P")
        case ch == '[': strings.write_string(&sb, "A")
        case ch == ']': // dropped
        case:           strings.write_rune(&sb, '_')
        }
    }
    return strings.to_string(sb)
}

mod_name :: proc(l: ^Lowerer, mod: ModId) -> string {
    return sanitize(filepath.stem(filepath.base(l.c.mods[mod].path)))
}

// _G<len><module><len><name>[I<len><type>...E]
// Length-prefixed so modules/names/types can't run into each other. Only
// [A-Za-z0-9_], so it's valid in any object format without quoting.
mangle :: proc(l: ^Lowerer, mod: ModId, name: string, targs: []TypeId = nil) -> string {
    m  := mod_name(l, mod)
    sb := strings.builder_make()
    fmt.sbprintf(&sb, "_G%d%s%d%s", len(m), m, len(name), name)
    if len(targs) > 0 {
        strings.write_string(&sb, "I")
        for t in targs {
            s := sanitize(tts(t))
            fmt.sbprintf(&sb, "%d%s", len(s), s)
        }
        strings.write_string(&sb, "E")
    }
    return unique_symbol(l, strings.to_string(sb))
}

unique_symbol :: proc(l: ^Lowerer, sym: string) -> string {
    s := sym
    if s in l.symbols do s = fmt.aprintf("%s_%d", sym, len(l.symbols))
    l.symbols[s] = {}
    return s
}

// ===========================================================================
// Declaration pass
// ===========================================================================

// type of an fn item: an instance's own type, or the object's resolved type
item_fn_type :: proc(l: ^Lowerer, id: ItemId) -> (TypeId, bool) {
    if info, ok := l.inst_info[id]; ok do return info.ty, true
    if oid, ok := l.c.item_objects[id]; ok {
        if t, has := get_obj(oid).type.(TypeId); has do return t, true
    }
    return 0, false
}

// generic templates produce no IR
is_template_fn :: proc(fty: TypeId) -> bool {
    return get_type(fty).fn.is_generic || is_generic(fty)
}

declare_item :: proc(l: ^Lowerer, mod: ModId, id: ItemId) {
    #partial switch it in get_item(id) {
    case FnDec:
        fty, ok := item_fn_type(l, id)
        if !ok do gala_panicf("fn \"%s\" has no resolved type", it.name)
        if is_template_fn(fty) do return

        // OPUS-5.6: only main and `export fn` are visible outside the program.
        // The C compiler can then drop unused functions and inline the rest.
        sym:     string
        linkage: Linkage = .Internal // OPUS-5.6: was .External
        if info, is_inst := l.inst_info[id]; is_inst {
            targs := make([]TypeId, len(get_type(fty).fn.args))
            for a, i in get_type(fty).fn.args do targs[i] = a.ty
            sym     = mangle(l, mod, it.name, targs)
            // ASTRA-6.2 FIX: Private instances cannot collide across independently compiled Gala units,
            // OPUS-5.6: .Internal is the default above now, so it isn't set here
            _ = info
        } else if is_entry_point(it.name, mod) { // OPUS-5.6: was any function called main
            sym = unique_symbol(l, "main")
            linkage = .External // OPUS-5.6
        } else if it.export_name {
            // OPUS-5.5: `export fn name` keeps `name` as its C symbol (external
            // linkage). check_exports already made sure the name is free.
            sym = it.name
            linkage = .External // OPUS-5.6
            l.symbols[sym] = {}
        } else {
            sym = mangle(l, mod, it.name)
        }
        declare_fn(l, id, mod, it.name, sym, fty, linkage, .Gala)

    case ExternFnDec:
        fty, ok := item_fn_type(l, id)
        if !ok do gala_panicf("extern fn \"%s\" has no resolved type", it.name)
        declare_fn(l, id, mod, it.name, it.name, fty, .External, .C)

    case StructDec:
        if len(it.generics) > 0 do return
        if tid, ok := l.c.item_types[id]; ok && !is_generic(tid) {
            lower_type(l, tid) // make sure the struct exists in the IR
        }

    case GlobalVarDec:
        declare_global(l, mod, id)
    case  ConstDec: {} // ignore

    case TypeAlias, Import, Forward, EnumDec:
        // nothing to emit
    }
}

declare_fn :: proc(l: ^Lowerer, id: ItemId, mod: ModId, name, symbol: string,
                   fty: TypeId, linkage: Linkage, cc: CallConv) -> IRFnId {
    fn := IRFunction{
        source = l.c.spans.items[id],
        name = name, symbol = symbol, mod = mod,
        type = lower_fn_type(l, fty, cc), call_conv = cc, linkage = linkage,
    }
    add_param_locals(l, &fn, fty, cc)
    append(&l.prog.fns, fn)
    fid := IRFnId(len(l.prog.fns) - 1)
    l.fn_cache[id] = fid
    return fid
}

declare_global :: proc(l: ^Lowerer, mod: ModId, id: ItemId) {
    it := get_item(id).(GlobalVarDec)
    oid, ok := l.c.item_objects[id]
    if !ok do gala_panicf("global \"%s\" has no object", it.name)
    vt, has := get_obj(oid).type.(TypeId)
    if !has do gala_panicf("global \"%s\" has no type after typechecking", it.name)

    append(&l.prog.globals, IRGlobal{
        name    = it.name,
        symbol  = mangle(l, mod, it.name),
        mod     = mod,
        type    = lower_type(l, vt),
        linkage = .Internal, // OPUS-5.6: was .External; there is no exported global
    })
    l.global_cache[id] = IRGlobalId(len(l.prog.globals) - 1)
}

// ===========================================================================
// Bodies
// ===========================================================================

lower_item :: proc(l: ^Lowerer, mod: ModId, id: ItemId) {
    #partial switch it in get_item(id) {
    case FnDec:
        fid, ok := l.fn_cache[id]
        if !ok do return // template
        lower_fn_body(l, fid, mod, it.block, item_fn_type_must(l, id))

    case GlobalVarDec:
        // pass 2 so the initialiser can reference any fn or global
        gid, ok := l.global_cache[id]
        if !ok do return
        lower_global_init(l, mod, id, gid, it)
    }
}

// Globals are initialised statically (the C backend emits `T g = <init>;`), so
// the value has to be a constant expression. Without this every global stays
// zero: FD_STDOUT, CHAR_*, KIND_* and BUILDER_CAPACITY included, which is why
// println wrote nothing.
// NOTE: assumes GlobalVarDec has a `value: ExprId` like VarDec. Adjust the field
// name (and skip the call when a global has no initialiser) to match the AST.
lower_global_init :: proc(l: ^Lowerer, mod: ModId, id: ItemId, gid: IRGlobalId, it: GlobalVarDec) {
    // ASTRA 6.2 FIX: Require an item object mapping.
    oid := item_obj(id)
    vt, ok := get_obj(oid).type.(TypeId)
    if !ok do gala_panicf("global \"%s\" has no type after typechecking", it.name)

    init_fn := get_init_fn(l)
    locals_before := len(l.prog.fns[init_fn].locals)
    scratch: [dynamic]IRStmt
    fb := FnBuilder{l = l, fn = init_fn, mod = mod, out = &scratch, source = l.c.spans.items[id], is_global = true}
    init := lower_expr_to(&fb, it.value, vt)

    // no side statements and no temps: a plain static initialiser
    // ASTRA-6.2 FIX: Emit only literal constants directly at C file scope,
    #partial switch _ in init.kind {
    case IRIntLit, IRFloatLit, IRBoolLit, IRStrLit, IRNullPtr, IRZero, IRFnRef:
        if len(scratch) == 0 && len(l.prog.fns[init_fn].locals) == locals_before {
            init.type = l.prog.globals[gid].type
            l.prog.globals[gid].init = init
            return
        }
    }

    // otherwise run it at startup
    for s in scratch do append(&l.init_body, s)
    target := new_expr_from(IRExpr{l.prog.globals[gid].type, IRGlobalRef{gid}})
    append(&l.init_body, IRAssign{source = fb.source, target = target, value = init})
}

item_fn_type_must :: proc(l: ^Lowerer, id: ItemId) -> TypeId {
    t, ok := item_fn_type(l, id)
    assert(ok)
    return t
}


lower_lambda_body :: proc(l: ^Lowerer, p: PendingLambda) {
    lower_fn_body(l, p.id, p.mod, p.block, p.fty)
}

// ===========================================================================
// Statements
// ===========================================================================

emit :: proc(fb: ^FnBuilder, s: IRStmt) { append(fb.out, s) }

new_local :: proc(fb: ^FnBuilder, name: string, ty: IRTypeId) -> IRLocalId {
    locals := &fb.l.prog.fns[fb.fn].locals
    append(locals, IRLocal{name = name, type = ty})
    return IRLocalId(len(locals) - 1)
}

lower_nested :: proc(fb: ^FnBuilder, b: Block) -> []IRStmt {
    saved := fb.out
    list: [dynamic]IRStmt
    fb.out = &list
    lower_block(fb, b)
    fb.out = saved
    return list[:]
}

lower_block :: proc(fb: ^FnBuilder, b: Block) {
    for sid in b.stmts do lower_stmt(fb, sid)
}

// lowers an expression whose side-statements must run only when it's evaluated
// (loop conditions, rhs of && / ||): they get wrapped in an IRSeq
lower_expr_scoped :: proc(fb: ^FnBuilder, id: ExprId) -> IRExpr {
    saved := fb.out
    list: [dynamic]IRStmt
    fb.out = &list
    e := lower_expr(fb, id)
    fb.out = saved
    if len(list) == 0 do return e
    return IRExpr{e.type, IRSeq{list[:], new_expr_from(e)}}
}

lower_stmt :: proc(fb: ^FnBuilder, id: StmtId) {
    previous := fb.source
    defer fb.source = previous
    if span, ok := fb.l.c.spans.stmts[id]; ok do fb.source = span
    l := fb.l
    switch s in get_stmt(id) {
    case VarDec:
        // ASTRA 6.2 FIX: Require a statement object mapping.
        oid := stmt_obj(id)
        vt, ok := get_obj(oid).type.(TypeId)
        if !ok do gala_panicf("variable \"%s\" has no type after typechecking", s.name)
        init := lower_expr_to(fb, s.value, vt)
        loc := new_local(fb, s.name, lower_type(l, vt))
        fb.local_of[oid] = loc
        emit(fb, IRLet{source = fb.source, local = loc, init = init})

    case Assignment:
        // compound ops are already `a = a op b` in the AST: don't apply them again
        target_gt := ir_expr_ty(l, s.target)
        before := fb.n_calls // OPUS-5.6
        target := new_expr_from(lower_expr(fb, s.target))
        // ASTRA-6.2 FIX: Evaluate a compound assignment destination exactly once,
        if s.compound {
            address := new_local(fb, "$destination", l.t_ptr)
            emit(fb, IRLet{source = fb.source, local = address, init = IRExpr{l.t_ptr, IRAddrOf{target}}})
            place := IRExpr{target.type, IRDeref{new_expr_from(IRExpr{l.t_ptr, IRLocalRef{address}})}}
            rhs := get_expr(s.value).(Binop).right
            value := lower_binary_rhs(fb, s.kind, place, rhs, target_gt)
            emit(fb, IRAssign{source = fb.source, target = new_expr_from(place), value = value})
            return
        }
        // OPUS-5.6: `a[i] = f()`: a[i] is chosen before f runs, like `a[i] += f()`
        op: Operand
        operand_begin(fb, &op)
        operand_end(fb, &op, lower_expr_to(fb, s.value, target_gt))
        if fb.n_calls != before do target = new_expr_from(pin_place(fb, target^))
        for st in op.stmts do emit(fb, st)
        emit(fb, IRAssign{source = fb.source, target = target, value = op.value})

    case Return:
        if e, ok := s.expr.(ExprId); ok do emit(fb, IRReturn{source = fb.source, value = lower_expr_to(fb, e, fb.ret_gt)})
        else                           do emit(fb, IRReturn{source = fb.source})

    case ExprId:
        emit(fb, IRExprStmt{source = fb.source, expr = lower_expr(fb, s)})

    case IfElse:
        // ASTRA-6.2 Place the destination after the entire if or switch.
        if id in get_ctx().control_labels {
            target := register_target(fb, id)
            lower_if(fb, s)
            emit(fb, IRBranchEnd{source = fb.source, id = target})
        } else {
            lower_if(fb, s)
        }

    case WhileLoop:
        lid := register_target(fb, id) // ASTRA-6.2 Register the checked loop destination.
        cond := lower_expr_scoped(fb, s.cond)
        body := lower_nested(fb, s.block)
        emit(fb, IRLoop{source = fb.source, id = lid, cond = cond, body = body})

    case ForLoop:
        lower_for(fb, s, id)

    // ASTRA-6.2 Use the destination selected by the checker for both jumps.
    case BreakStmt:
        emit(fb, IRBreak{source = fb.source, loop = fb.targets[get_ctx().jump_targets[id]]})

    case ContinueStmt:
        emit(fb, IRContinue{source = fb.source, loop = fb.targets[get_ctx().jump_targets[id]]})

    // OPUS-5.5: the taken branch is emitted in place; the others never exist
    case ComptimeIf:
        if s.chosen >= 0 do for sid in s.branches[s.chosen].block.stmts do lower_stmt(fb, sid)
    case ComptimeForLoop:
        lower_ct_for(fb, s)

    case ComptimeAssert: // OPUS-5.5: nothing at run time
    }
}

// The checker stored one value for each iteration. Give every copy fresh
// locals so references already emitted keep pointing at their own bindings.
lower_ct_for :: proc(fb: ^FnBuilder, s: ComptimeForLoop) {
    if len(s.values) == 0 do return
    first := s.names[0]
    gt := get_obj(first.oid).type.(TypeId)
    for value, i in s.values {
        init := lower_ct_value(fb, gt, value)
        loc := new_local(fb, first.name, init.type)
        fb.local_of[first.oid] = loc
        emit(fb, IRLet{source = fb.source, local = loc, init = init})

        if len(s.names) == 2 {
            index := s.names[1]
            idx := new_local(fb, index.name, fb.l.t_i64)
            fb.local_of[index.oid] = idx
            emit(fb, IRLet{source = fb.source, local = idx, init = int_lit(fb.l.t_i64, u64(i))})
        }
        lower_block(fb, s.block)
    }
    for n in s.names do delete_key(&fb.local_of, n.oid)
}

// Keep the magnitude in i128 until after negation, including min(i64).
lower_ct_integer :: proc(ty: IRTypeId, n: i128) -> IRExpr {
    if n >= 0 do return int_lit(ty, u64(n))
    return IRExpr{ty, IRUnary{.Neg, new_expr_from(int_lit(ty, u64(-n)))}}
}

lower_ct_value :: proc(fb: ^FnBuilder, gt: TypeId, value: CtValue) -> IRExpr {
    l := fb.l
    ty := lower_type(l, gt)
    #partial switch v in value {
    case ConstLit:
        switch x in v.value {
        case i128:   return lower_ct_integer(ty, x)
        case f64:    return IRExpr{ty, IRFloatLit{x}}
        case bool:   return IRExpr{ty, IRBoolLit{x}}
        case string: return IRExpr{ty, IRStrLit{x}}
        }
    case CtEnum:
        return lower_ct_integer(ty, i128(v.value))
    case CtType:
        // Symbolic IDs in TypeField.typeid become runtime table indices here.
        return int_lit(ty, type_index(l, TypeId(v)))
    case CtAggregate:
        t := get_type(gt)^
        if v.count == 0 || (len(v.items) == 0 && t.kind != .Slice) {
            return IRExpr{ty, IRZero{}}
        }
        items := make([]IRExpr, v.count)
        for i in 0..<v.count {
            child: TypeId
            if t.kind == .Struct {
                child = t.structure.fields[i].type
            } else {
                child = get_indexable_type(gt)
            }
            if i < len(v.items) {
                items[i] = lower_ct_value(fb, child, v.items[i])
            } else {
                items[i] = IRExpr{lower_type(l, child), IRZero{}}
            }
        }
        if t.kind != .Slice do return IRExpr{ty, IRAggregate{items}}

        // A nonempty slice needs backing storage for the whole iteration.
        arr := intern_type(Type{kind = .FixedSizeArray,
            fixed_size_array = {type = t.slice.type, size = v.count}})
        arr_ty := lower_type(l, arr)
        tmp := new_local(fb, "$ct_array", arr_ty)
        emit(fb, IRLet{source = fb.source, local = tmp, init = IRExpr{arr_ty, IRAggregate{items}}})
        place := IRExpr{arr_ty, IRLocalRef{tmp}}
        pair := make([]IRExpr, 2)
        pair[0] = IRExpr{l.t_ptr, IRAddrOf{new_expr_from(place)}}
        pair[1] = int_lit(l.t_i64, u64(v.count))
        return IRExpr{ty, IRAggregate{pair}}
    }
    gala_panic("Invalid compile-time loop value after typechecking")
}

lower_if :: proc(fb: ^FnBuilder, s: IfElse) {
    // if / else if / else  =>  nested IRIf, built from the back. every `else if`
    // condition is lowered inside its own list so its temps run only when reached
    tail: []IRStmt
    if s.has_else_block do tail = lower_nested(fb, s.else_block)

    for i := len(s.alt) - 1; i >= 0; i -= 1 {
        alt := s.alt[i]
        previous := fb.source
        defer fb.source = previous
        if span, ok := fb.l.c.spans.exprs[alt.cond]; ok do fb.source = span
        saved := fb.out
        list: [dynamic]IRStmt
        fb.out = &list
        cond := lower_expr(fb, alt.cond)
        then_body := lower_nested(fb, alt.block)
        append(&list, IRIf{source = fb.source, cond = cond, then_body = then_body, else_body = tail})
        fb.out = saved
        tail = list[:]
    }
    cond := lower_expr(fb, s.base_cond)
    then_body := lower_nested(fb, s.base_block)
    emit(fb, IRIf{source = fb.source, cond = cond, then_body = then_body, else_body = tail})
}

// for a, b in iterable { body }   (arrays, slices, strings)
//   a = element, b = index (optional)
//   =>  let $iter = iterable; let $i = 0
//       loop ($i < len) { let a = $iter[$i]; body } step { $i = $i + 1 }
// ASTRA-6.2 Compare slice iteration indices against an unsigned 64-bit bound.
lower_for :: proc(fb: ^FnBuilder, s: ForLoop, id: StmtId) {
    l := fb.l
    if len(s.names) < 1 || len(s.names) > 2 {
        gala_panic("for: expected 1 or 2 names")
    }
    it_gt := ir_expr_ty(l, s.expr)
    kind := get_type(it_gt).kind

    iter_val := lower_expr(fb, s.expr)
    tmp := new_local(fb, "$iter", iter_val.type)
    emit(fb, IRLet{source = fb.source, local = tmp, init = iter_val})
    // ASTRA-6.2 FIX: Use the bound's width and signedness for counted loops,
    counted := is_integer(it_gt)
    counter_ty := iter_val.type if counted else l.t_i64
    idx := new_local(fb, "$i", counter_ty)
    emit(fb, IRLet{source = fb.source, local = idx, init = int_lit(counter_ty, 0)})
    tmp_e := IRExpr{iter_val.type, IRLocalRef{tmp}}
    i_e := IRExpr{counter_ty, IRLocalRef{idx}}

    count_e := tmp_e
    #partial switch kind {
    case .FixedSizeArray:
        count_e = int_lit(l.t_i64, u64(get_type(it_gt).fixed_size_array.size))
    case .Slice, .String:
        count_e = IRExpr{l.t_i64, IRField{new_expr_from(tmp_e), 1}}
    }
    cmp: IRBinOp = .ULt if kind == .Slice || (counted && is_integer_unsigned(it_gt)) else .SLt
    cond := IRExpr{l.t_bool, IRBinary{cmp, new_expr_from(i_e), new_expr_from(count_e)}}
    step := make([]IRStmt, 1)
    step[0] = IRAssign{
        source = fb.source,
        target = new_expr_from(i_e),
        value  = IRExpr{counter_ty, IRBinary{.Add, new_expr_from(i_e), new_expr_from(int_lit(counter_ty, 1))}},
    }

    lid := register_target(fb, id) // ASTRA-6.2 Register the checked loop destination.
    saved := fb.out
    body: [dynamic]IRStmt
    fb.out = &body

    // ASTRA-6.2 FIX: A counted loop exposes its counter directly,
    if counted {
        fb.local_of[s.names[0].oid] = idx
    } else {
        elem_gt: TypeId
        if kind == .String {
            elem_gt = ty_from_name("byte")
        } else {
            elem_gt, _ = index_elem_type(it_gt)
        }
        elem_ty := lower_type(l, elem_gt)

        elem_e: IRExpr
        if kind == .FixedSizeArray {
            elem_e = IRExpr{elem_ty, IRIndex{new_expr_from(tmp_e), new_expr_from(i_e)}}
        } else {
            data := IRExpr{l.t_ptr, IRField{new_expr_from(tmp_e), 0}}
            addr := IRExpr{l.t_ptr, IRPtrOffset{
                ptr = new_expr_from(data), index = new_expr_from(i_e), elem = elem_ty,
            }}
            elem_e = IRExpr{elem_ty, IRDeref{new_expr_from(addr)}}
        }

        elem_loc := new_local(fb, s.names[0].name, elem_ty)
        fb.local_of[s.names[0].oid] = elem_loc
        // the index is just the loop counter. loop vars are immutable, so no copy
        if len(s.names) == 2 do fb.local_of[s.names[1].oid] = idx
        emit(fb, IRLet{source = fb.source, local = elem_loc, init = elem_e})
    }
    lower_block(fb, s.block)
    fb.out = saved

    emit(fb, IRLoop{source = fb.source, id = lid, cond = cond, body = body[:], step = step})
}

// ASTRA-6.2 A generic clone or a second lowering gets its own backend target IDs.
register_target :: proc(fb: ^FnBuilder, stmt: StmtId) -> IRLoopId {
    id := IRLoopId(fb.n_loops)
    fb.n_loops += 1
    fb.targets[stmt] = id
    return id
}

// ===========================================================================
// Expressions
// ===========================================================================

// type of an expression as the checker saw it (casts/literals fall back to the
// type the resolver attached)
ir_expr_ty :: proc(l: ^Lowerer, id: ExprId) -> TypeId {
    if t, ok := l.c.tc_types[id]; ok do return t
    if t, ok := l.c.expr_types[id]; ok do return t
    compile_error(get_span(id), "expression has no type after typechecking") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
}

new_expr_from :: proc(e: IRExpr) -> ^IRExpr {
    p := new(IRExpr)
    p^ = e
    return p
}

int_lit :: proc(ty: IRTypeId, v: u64) -> IRExpr { return IRExpr{ty, IRIntLit{v}} }

// ---- any boxing ----
// The typed AST stays as the checker left it. Wherever a value flows into a
// slot of a known type (arg, vardec, assign, return, field, element), the
// lowerer boxes it if that slot is `any` and the value isn't already one.

needs_box :: proc(to, from: TypeId) -> bool {
    return get_type(to).kind == .Any && get_type(from).kind != .Any
}

lower_expr_to :: proc(fb: ^FnBuilder, id: ExprId, to_gt: TypeId) -> IRExpr {
    e := lower_expr(fb, id)
    from_gt := ir_expr_ty(fb.l, id)
    if !needs_box(to_gt, from_gt) do return e

    // numbers can still be untyped here (propagate_type skips Number):
    // box them as what `x := 1` would be
    if is_untyped(from_gt) {
        d, ok, msg := get_assignable_default_type(from_gt)
        if !ok {
            compile_error(get_span(id), "can't box into any: {}", msg) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        from_gt = d
    }
    return box_any(fb, e, from_gt)
}

// ASTRA-6.2 FIX: Allocate permanent storage for values borrowed by global initializers,
global_backing :: proc(fb: ^FnBuilder, ty: IRTypeId) -> IRExpr {
    l := fb.l
    gid := IRGlobalId(len(l.prog.globals))
    append(&l.prog.globals, IRGlobal{
        name = "$backing", symbol = unique_symbol(l, fmt.aprintf("_Gbacking%d", gid)),
        mod = fb.mod, type = ty, linkage = .Internal,
    })
    return IRExpr{ty, IRGlobalRef{gid}}
}

// any = { ptr to a stack copy of the value, type id }. The copy is a local of
// the current fn, so the any is only valid while that fn is running.
box_any :: proc(fb: ^FnBuilder, v: IRExpr, gt: TypeId) -> IRExpr {
    l := fb.l
    // ASTRA-6.2 FIX: A global any must outlive the initializer's stack frame,
    stmts := make([]IRStmt, 1)
    place: IRExpr
    if fb.is_global {
        place = global_backing(fb, v.type)
        stmts[0] = IRAssign{target = new_expr_from(place), value = v}
    } else {
        tmp := new_local(fb, "$box", v.type)
        stmts[0] = IRLet{local = tmp, init = v}
        place = IRExpr{v.type, IRLocalRef{tmp}}
    }
    elems := make([]IRExpr, 2)
    elems[0] = IRExpr{l.t_ptr, IRAddrOf{new_expr_from(place)}}
    // runtime type id = index into the type table (registers gt and, via
    // build_type_table, everything reachable from it)
    elems[1] = int_lit(l.t_i64, type_index(l, gt))
    value := IRExpr{l.t_any, IRAggregate{elems}}
    return IRExpr{l.t_any, IRSeq{stmts, new_expr_from(value)}}
}

// ASTRA-6.2 Construct the native slice descriptor from the two evaluated operands.
lower_expr :: proc(fb: ^FnBuilder, id: ExprId) -> IRExpr {
    l := fb.l
    gt := ir_expr_ty(l, id)
    ty := lower_type(l, gt)

    // OPUS-5.6: an untyped integer used as a pointer (`p != 0`, `p == -1`) is one
    // constant address. The checker made sure it is known.
    if is_pointer(gt) {
        #partial switch _ in get_expr(id) {
        case Number, UnNegative, Binop, SizeOf, TypeIdOf:
            if n, known := const_int(id); known do return int_lit(ty, u64(n & i128(max(u64))))
        }
    }

    switch e in get_expr(id) {
    case Number:
        if is_float(gt) || get_type(gt).kind == .UntypedFloat {
            v, _ := strconv.parse_f64(e.text)
            return IRExpr{ty, IRFloatLit{v}}
        }
        n, _ := parse_integer_literal(e.text)
        return int_lit(ty, u64(n))

    case BoolLitTrue:  return IRExpr{ty, IRBoolLit{true}}
    case BoolLitFalse: return IRExpr{ty, IRBoolLit{false}}
    case String:       return IRExpr{ty, IRStrLit{e.s}}

    case Symbol:
        return lower_symbol(fb, id, ty)

    case Binop:
        // Narrow a literal expression once, after its arithmetic (e.g. 300 / 2).
        if is_integer(gt) || is_byte_like(gt) {
            if n, known := const_int(id); known do return int_lit(ty, u64(n))
        }
        return lower_binop(fb, e, ty)

    case UnNegative:
        op := IRUnOp.FNeg if is_float(ir_expr_ty(l, e.expr)) else IRUnOp.Neg
        return IRExpr{ty, IRUnary{op, new_expr_from(lower_expr(fb, e.expr))}}

    case UnNot:
        return IRExpr{ty, IRUnary{.Not, new_expr_from(lower_expr(fb, e.expr))}}

    case Ternary: // OPUS-5.5: each branch keeps its own temporaries, so the other side's never run
        return IRExpr{ty, IRSelect{
            cond       = new_expr_from(lower_expr(fb, e.cond)),
            then_value = new_expr_from(lower_expr_scoped(fb, e.then_expr)),
            else_value = new_expr_from(lower_expr_scoped(fb, e.else_expr)),
        }}

    case Reference:
        return IRExpr{ty, IRAddrOf{new_expr_from(lower_expr(fb, e.expr))}}

    case Deref:
        return IRExpr{ty, IRDeref{new_expr_from(lower_expr(fb, e.expr))}}

    case FieldAccess:
        return lower_field_access(fb, id, e, ty) // OPUS-5.5: passes id for the span

    case Index:
        return lower_index(fb, e, ty)

    case SliceFrom:
        elems := make([]IRExpr, 2)
        elems[0] = lower_expr(fb, e.pointer)
        elems[1] = lower_expr(fb, e.count)
        return IRExpr{ty, IRAggregate{elems}}
    case TakeSlice:
        return lower_take_slice(fb, e, ty)

    case Cast:
        if e.coerce do return lower_expr_to(fb, e.target, gt) // OPUS-5.6: typed constant
        return lower_cast(fb, e.target, gt, ty)

    case Transmute:
        return IRExpr{ty, IRConvert{.Bitcast, new_expr_from(lower_expr(fb, e.target))}}

    case FnCall:
        return lower_call(fb, id, e, ty)

    case AggregateLit:
        return lower_aggregate(fb, id, e, gt, ty)

    case FixedSizeArray:
        return lower_array_lit(fb, e, gt, ty)

    case SliceLit: // OPUS-5.5
        return lower_slice_lit(fb, e, gt, ty)

    case FnLit:
        return lower_fn_lit(fb, e, gt, ty, fb.l.c.spans.exprs[id])
    case GenericInst:
        // standalone `f::<A, B>`: a reference to the instance's cloned fn.
        // (as a call target, lower_call handles it through call_instances[call id])
        inst, ok := l.c.call_instances[id]
        if !ok {
            compile_error(get_span(id), "generic instantiation was never typechecked") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        item := l.c.fn_templates[inst.template].instances[inst.instance_key].resolved_item
        fid, declared := l.fn_cache[item]
        if !declared {
            gala_panicf("generic instance {} of {} wasn't declared (is the clone in its module's ast.items?)",
                inst.instance_key, inst.template)
        }
        return IRExpr{ty, IRFnRef{fid}}
    case SizeOf:
        return int_lit(ty, u64(type_size(queried_type(l, id, e.expr))))

    case TypeIdOf:
        // same number box_any stores in an any's type slot
        return int_lit(ty, type_index(l, queried_type(l, id, e.expr)))

    case Len:
        t := ir_expr_ty(l, e.target)
        if get_type(t).kind == .FixedSizeArray {
            return int_lit(ty, u64(get_type(t).fixed_size_array.size))
        }
        // slice / string: runtime read of the length field
        n := IRExpr{l.t_i64, IRField{new_expr_from(lower_expr(fb, e.target)), 1}}
        // ASTRA-6.2 Convert the stored count once the surrounding expression has a type.
        // OPUS-5.6: a length can't become a pointer any more (.IntToPtr removed)
        if ty == l.t_i64 do return n
        conv: IRConvKind = .Trunc
        if is_float(gt) {
            conv = .UIToFP if get_type(t).kind == .Slice else .SIToFP
        }
        return IRExpr{ty, IRConvert{conv, new_expr_from(n)}}

    case TypeInfoOf:
        return IRExpr{ty, IRTypeInfoRef{new_expr_from(lower_expr(fb, e.expr))}}
    case ImplicitSelector:
        // `.RED`: the checker settled our type on the enum, so gt is the enum
        v, found := enum_variant_value(gt, e.field)
        if !found {
            compile_error(get_span(id), "enum {} has no variant \"%s\"", tts(gt), e.field) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        return enum_const(ty, v)
    }
    compile_error(get_span(id), "lower_expr: unhandled expression") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
}

// the type a size_of / type_id asks about. The checker stores it in expr_types
// (type form: resolved by the resolver, expression form: defaulted by the checker)
queried_type :: proc(l: ^Lowerer, id: ExprId, expr: $E) -> TypeId {
    if t, ok := l.c.expr_types[id]; ok do return t
    if ex, ok := expr.(ExprId); ok {
        t, ok2, msg := get_assignable_default_type(ir_expr_ty(l, ex))
        if !ok2 do gala_panicf("can't take the type of this expression: {}", msg)
        return t
    }
    compile_error(get_span(id), "size_of / type_id: no resolved type") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
}

lower_symbol :: proc(fb: ^FnBuilder, id: ExprId, ty: IRTypeId) -> IRExpr {
    l := fb.l
    oid, has := l.c.expr_objects[id]
    if !has do gala_panic("symbol was never resolved")

    if loc, ok := fb.local_of[oid]; ok do return IRExpr{ty, IRLocalRef{loc}}

    o := get_obj(oid)
    if o.kind == .Argument {
        // params are locals 0..n-1; match by name (no shadowing, so names are unique)
        for n, i in fb.arg_names {
            if n == o.name do return IRExpr{ty, IRLocalRef{IRLocalId(i)}}
        }
        gala_panicf("argument \"%s\" isn't a parameter of this function", o.name)
    }

    item, ok := l.obj_items[oid]
    if !ok do gala_panicf("symbol \"%s\" is neither a local nor an item", o.name)

    if fid, ok := l.fn_cache[item]; ok do return IRExpr{ty, IRFnRef{fid}}
    if gid, ok := l.global_cache[item]; ok do return IRExpr{ty, IRGlobalRef{gid}}
    gala_panicf("item \"%s\" was never declared (is it a generic template used without a call?)", o.name)
}

lower_binop :: proc(fb: ^FnBuilder, b: Binop, ty: IRTypeId) -> IRExpr {
    l := fb.l
    operand_ty := ir_expr_ty(l, b.left)
    if b.kind == .Equal || b.kind == .NotEqual {
        left_union := is_tagged_union(get_type(operand_ty))
        right_union := is_tagged_union(get_type(ir_expr_ty(l, b.right)))
        if left_union != right_union {
            value := b.left if left_union else b.right
            selector := b.right if left_union else b.left
            tag_gt := get_type(ir_expr_ty(l, value)).structure.fields[0].type
            base := lower_expr(fb, value)
            tag := IRExpr{lower_type(l, tag_gt), IRField{new_expr_from(base), 0}}
            return make_binop(fb, b.kind, tag, lower_expr(fb, selector), tag_gt)
        }
    }
    // ASTRA-6.2 FIX: Reuse operand lowering for ordinary and compound operations,
    before := fb.n_calls // OPUS-5.6
    left := lower_expr(fb, b.left)
    return lower_binary_rhs(fb, b.kind, left, b.right, operand_ty, fb.n_calls != before)
}

// OPUS-5.6: + lhs_calls: evaluating lhs calls something (see Operand)
lower_binary_rhs :: proc(fb: ^FnBuilder, kind: BinopKind, lhs: IRExpr, right: ExprId, operand_ty: TypeId, lhs_calls := false) -> IRExpr {
    l := fb.l
    ty := lhs.type

    #partial switch kind {
    case .LogicalAnd, .LogicalOr:
        rhs := lower_expr_scoped(fb, right)
        return IRExpr{ty, IRLogical{
            is_and = kind == .LogicalAnd, lhs = new_expr_from(lhs), rhs = new_expr_from(rhs),
        }}
    }
    // OPUS-5.6: both sides in order (rhs was lowered in place below)
    ops: [2]Operand
    ops[0].value, ops[0].calls = lhs, lhs_calls
    operand_begin(fb, &ops[1])
    operand_end(fb, &ops[1], lower_expr(fb, right))
    sequence_operands(fb, ops[:])
    lhs, rhs := ops[0].value, ops[1].value

    // OPUS-5.6: pointer + and - removed. The checker never let them through.
    return make_binop(fb, kind, lhs, rhs, operand_ty) // OPUS-5.6: rhs lowered above
}

// picks the exact IR op from the *operand* type
make_binop :: proc(fb: ^FnBuilder, k: BinopKind, lhs, rhs: IRExpr, operand: TypeId) -> IRExpr {
    operand := repr_type(operand)
    l := fb.l
    f   := is_float(operand) || get_type(operand).kind == .UntypedFloat
    sgn := is_integer_signed(operand) || get_type(operand).kind == .UntypedInteger
    op: IRBinOp
    cmp := false

    switch k {
    case .Addition:     op = .FAdd if f else .Add
    case .Subtraction:  op = .FSub if f else .Sub
    case .Multiply:     op = .FMul if f else .Mul
    case .Divide:       op = .FDiv if f else (.SDiv if sgn else .UDiv)
    case .Modulo:       op = .SRem if sgn else .URem
    case .BitAnd:       op = .And
    case .BitOr:        op = .Or
    case .BitXor:       op = .Xor
    case .ShiftLeft:    op = .Shl
    case .ShiftRight:   op = .AShr if sgn else .LShr
    case .Equal:        op = .FEq if f else .Eq;  cmp = true
    case .NotEqual:     op = .FNe if f else .Ne;  cmp = true
    case .Less:         op = .FLt if f else (.SLt if sgn else .ULt); cmp = true
    case .LessEqual:    op = .FLe if f else (.SLe if sgn else .ULe); cmp = true
    case .Greater:      op = .FGt if f else (.SGt if sgn else .UGt); cmp = true
    case .GreaterEqual: op = .FGe if f else (.SGe if sgn else .UGe); cmp = true
    case .LogicalAnd, .LogicalOr: gala_panic("logical ops go through IRLogical")
    }
    // ASTRA-6.2 FIX: Compare the bytes of strings instead of their C struct wrappers,
    if get_type(operand).kind == .String {
        if k == .Equal do op = .StrEq
        if k == .NotEqual do op = .StrNe
    }
    res_ty := l.t_bool if cmp else lhs.type
    return IRExpr{res_ty, IRBinary{op, new_expr_from(lhs), new_expr_from(rhs)}}
}

lower_field_access :: proc(fb: ^FnBuilder, id: ExprId, e: FieldAccess, ty: IRTypeId) -> IRExpr { // OPUS-5.5: + id
    l := fb.l

    // `Color.RED`: the target names an enum type, the whole thing is the variant's constant
    if _, is_sym := get_expr(e.target).(Symbol); is_sym {
        if tid, names_type := l.c.expr_types[e.target]; names_type {
            v, found := enum_variant_value(tid, e.field)
            if !found do gala_panicf("enum {} has no variant \"%s\"", tts(tid), e.field)
            return enum_const(ty, v)
        }
    }

    base_gt := ir_expr_ty(l, e.target)
    base := lower_expr(fb, e.target)
    if e.unpack_count != 0 {
        return IRExpr{ty, IRField{new_expr_from(base), u32(e.result_index)}}
    }

    // OPUS-5.6: auto-deref through a pointer removed. The checker never let `p.x`
    // through, it is written `p^.x`.
    
    if is_tagged_union(get_type(base_gt)) {
        return lower_tagged_projection(fb, id, base, base_gt, e, ty) // OPUS-5.5: + id, mode in e
    }
    if get_type(base_gt).kind == .Union {
        found := false
        for f in get_type(base_gt).union_fields {
            if f.name == e.field { found = true; break }
        }
        if !found do gala_panicf("no field \"%s\"", e.field)
        return union_field_ref(fb, base, ty)
    }

    fields, ok := struct_fields(base_gt)
    if !ok do gala_panicf("type {} has no fields", tts(base_gt))
    for f, i in fields {
        if f.name == e.field do return IRExpr{ty, IRField{new_expr_from(base), u32(i)}}
    }
    gala_panicf("no field \"%s\"", e.field)
}

// all union fields live at offset 0, so a field is the blob's address read as ^T.
// rvalue unions (call results, literals) are spilled so they have an address
union_field_ref :: proc(fb: ^FnBuilder, base: IRExpr, ty: IRTypeId) -> IRExpr {
    place := base
    if !ir_is_place(place) {
        tmp := new_local(fb, "$un", base.type)
        emit(fb, IRLet{source = fb.source, local = tmp, init = base})
        place = IRExpr{base.type, IRLocalRef{tmp}}
    }
    addr := IRExpr{fb.l.t_ptr, IRAddrOf{new_expr_from(place)}}
    return IRExpr{ty, IRDeref{new_expr_from(addr)}}
}

// pointer to element `idx` of a slice/string value (evaluated once, via temps by the caller)
slice_elem_addr :: proc(l: ^Lowerer, base, idx: IRExpr, elem: IRTypeId) -> IRExpr {
    data := IRExpr{l.t_ptr, IRField{new_expr_from(base), 0}}
    return IRExpr{l.t_ptr, IRPtrOffset{
        ptr = new_expr_from(data), index = new_expr_from(idx), elem = elem,
    }}
}

lower_index :: proc(fb: ^FnBuilder, e: Index, ty: IRTypeId) -> IRExpr {
    l := fb.l
    base_gt := ir_expr_ty(l, e.target)
    base := lower_expr(fb, e.target)
    // OPUS-5.6: when the index calls something, the base is settled first
    op: Operand
    operand_begin(fb, &op)
    operand_end(fb, &op, lower_expr(fb, e.index))
    if op.calls do base = pin_place(fb, base) if ir_is_place(base) && get_type(base_gt).kind == .FixedSizeArray else spill(fb, base)
    for s in op.stmts do emit(fb, s)
    idx := op.value

    // TODO: optional bounds check (IRIf + panic call)
    #partial switch get_type(base_gt).kind {
    case .FixedSizeArray:
        return IRExpr{ty, IRIndex{new_expr_from(base), new_expr_from(idx)}}
    case .Slice, .String:
        addr := slice_elem_addr(l, base, idx, ty)
        return IRExpr{ty, IRDeref{new_expr_from(addr)}}
    }
    gala_panic("lower_index: not indexable")
}

// can we take &expr at the IR level?
ir_is_place :: proc(e: IRExpr) -> bool {
    #partial switch k in e.kind {
    case IRLocalRef, IRGlobalRef, IRDeref: return true
    case IRField: return ir_is_place(k.base^)
    case IRIndex: return ir_is_place(k.base^)
    }
    return false
}

// t[a:b] => { data + a*sz, b - a }. base/bounds go in temps: each is used twice
lower_take_slice :: proc(fb: ^FnBuilder, e: TakeSlice, ty: IRTypeId) -> IRExpr {
    l := fb.l
    base_gt := ir_expr_ty(l, e.target)
    kind := get_type(base_gt).kind
    if kind != .Slice && kind != .String && kind != .FixedSizeArray {
        gala_panic("lower_take_slice: not sliceable", kind)
    }

    elem_gt: TypeId
    if kind == .String { elem_gt = ty_from_name("byte") } else { elem_gt, _ = index_elem_type(base_gt) }
    elem := lower_type(l, elem_gt)

    // ASTRA-6.2 FIX: Share bound evaluation for global and local slices,
    base := lower_expr(fb, e.target)
    data, length: IRExpr

    if kind == .FixedSizeArray {
        place := base
        if !ir_is_place(place) {
            // ASTRA-6.2 FIX: Global slices of array temporaries need permanent backing storage,
            if fb.is_global {
                place = global_backing(fb, base.type)
                emit(fb, IRAssign{source = fb.source, target = new_expr_from(place), value = base})
            } else {
                tmp := new_local(fb, "$arr", base.type)
                emit(fb, IRLet{source = fb.source, local = tmp, init = base})
                place = IRExpr{base.type, IRLocalRef{tmp}}
            }
        }
        data   = IRExpr{l.t_ptr, IRAddrOf{new_expr_from(place)}}
        length = int_lit(l.t_i64, u64(get_type(base_gt).fixed_size_array.size))
    } else {
        btmp := new_local(fb, "$sl", base.type)
        emit(fb, IRLet{source = fb.source, local = btmp, init = base})
        base_e := IRExpr{base.type, IRLocalRef{btmp}}
        data   = IRExpr{l.t_ptr, IRField{new_expr_from(base_e), 0}}
        length = IRExpr{l.t_i64, IRField{new_expr_from(base_e), 1}}
    }

    bound :: proc(fb: ^FnBuilder, name: string, empty: bool, ex: ExprId, dflt: IRExpr) -> IRExpr {
        v := dflt if empty else lower_expr(fb, ex)
        t := new_local(fb, name, fb.l.t_i64)
        emit(fb, IRLet{source = fb.source, local = t, init = v})
        return IRExpr{fb.l.t_i64, IRLocalRef{t}}
    }
    start := bound(fb, "$lo", e.empty_start, e.start, int_lit(l.t_i64, 0))
    end   := bound(fb, "$hi", e.empty_end,   e.end,   length)

    ptr := IRExpr{l.t_ptr, IRPtrOffset{
        ptr = new_expr_from(data), index = new_expr_from(start), elem = elem,
    }}
    n := IRExpr{l.t_i64, IRBinary{.Sub, new_expr_from(end), new_expr_from(start)}}
    elems := make([]IRExpr, 2)
    elems[0], elems[1] = ptr, n
    return IRExpr{ty, IRAggregate{elems}}
}

// U{ b = 1.0 } => { let $un = zeroinit; *(T*)&$un = value; yield $un }
lower_union_lit :: proc(fb: ^FnBuilder, e: AggregateLit, gt: TypeId, ty: IRTypeId) -> IRExpr {
    l := fb.l
    fields := get_type(gt).union_fields

    pick := -1
    init_id: ExprId
    if len(e.positional) > 0 {
        if len(e.positional) > 1 || len(fields) == 0 {
            gala_panic("union literal can initialise only one field")
        }
        pick, init_id = 0, e.positional[0].expr
    } else {
        for f, i in fields {
            if fi, ok := e.fields[f.name]; ok {
                if pick != -1 do gala_panic("union literal can initialise only one field")
                pick, init_id = i, fi.expr
            }
        }
    }
    if pick == -1 do return IRExpr{ty, IRZero{}} // U{}

    value := lower_expr_to(fb, init_id, fields[pick].type)
    tmp   := new_local(fb, "$un", ty)
    place := IRExpr{ty, IRLocalRef{tmp}}
    stmts := make([]IRStmt, 2)
    stmts[0] = IRLet{local = tmp, init = IRExpr{ty, IRZero{}}}
    stmts[1] = IRAssign{
        target = new_expr_from(union_field_ref(fb, place, lower_type(l, fields[pick].type))),
        value  = value,
    }
    return IRExpr{ty, IRSeq{stmts, new_expr_from(place)}}
}

lower_aggregate :: proc(fb: ^FnBuilder, id: ExprId, e: AggregateLit, gt: TypeId, ty: IRTypeId) -> IRExpr {
    l := fb.l
    st := get_type(gt)
    // OPUS-5.6: `{a, b}` that the checker made an array or a slice
    if st.kind == .FixedSizeArray || st.kind == .Slice {
        ids := make([]ExprId, len(e.positional))
        for f, i in e.positional do ids[i] = f.expr
        if st.kind == .Slice do return lower_slice_lit(fb, SliceLit{initialiser = ids}, gt, ty)
        return lower_array_lit(fb, FixedSizeArray{initialiser = ids}, gt, ty)
    }
    if st.kind == .Results {
        // Sequence explicitly. C aggregate initializers need not run left to right.
        parts := st.results
        elems := make([]IRExpr, len(parts))
        for part, i in parts {
            init := lower_expr_to(fb, e.positional[i].expr, part)
            tmp := new_local(fb, "$result", init.type)
            emit(fb, IRLet{source = fb.source, local=tmp, init=init})
            elems[i] = IRExpr{init.type, IRLocalRef{tmp}}
        }
        return IRExpr{ty, IRAggregate{elems}}
    }
    if st.kind == .Union do return lower_union_lit(fb, e, gt, ty)
    if is_tagged_union(st) {
        fields := st.structure.fields
        storage := fields[1].type
        variants := get_type(storage).union_fields
        for variant, index in variants {
            if variant.name in e.fields {
                pair := make([]IRExpr, 2)
                pair[0] = enum_const(lower_type(l, fields[0].type), i64(index))
                pair[1] = lower_union_lit(fb, e, storage, lower_type(l, storage))
                return IRExpr{ty, IRAggregate{pair}}
            }
        }
        gala_panic("Missing checked tagged union variant")
    }
    if st.kind != .Struct do gala_panic("aggregate literal of a non-struct type")

    ops := make([]Operand, len(st.structure.fields)) // OPUS-5.6: in declaration order
    elems := make([]IRExpr, len(st.structure.fields))
    for f, i in st.structure.fields {
        fty := lower_type(l, f.type)
        operand_begin(fb, &ops[i]) // OPUS-5.6
        defer operand_end(fb, &ops[i], elems[i]) // OPUS-5.6
        if len(e.positional) > 0 {
            if i < len(e.positional) {
                elems[i] = lower_expr_to(fb, e.positional[i].expr, f.type)
            } else {
                elems[i] = IRExpr{fty, IRZero{}}
            }
        } else if init, ok := e.fields[f.name]; ok {
            elems[i] = lower_expr_to(fb, init.expr, f.type)
        } else {
            elems[i] = IRExpr{fty, IRZero{}} // TODO: field defaults
        }
    }
    sequence_operands(fb, ops) // OPUS-5.6
    for op, i in ops do elems[i] = op.value // OPUS-5.6
    return IRExpr{ty, IRAggregate{elems}}
}

lower_array_lit :: proc(fb: ^FnBuilder, e: FixedSizeArray, gt: TypeId, ty: IRTypeId) -> IRExpr {
    l := fb.l
    at := get_type(gt).fixed_size_array
    if len(e.initialiser) == 0 do return IRExpr{ty, IRZero{}}

    elem_ty := lower_type(l, at.type)
    elems := make([]IRExpr, at.size)
    copy(elems, lower_exprs_to(fb, e.initialiser, at.type)) // OPUS-5.6: left to right
    for i in len(e.initialiser)..<at.size do elems[i] = IRExpr{elem_ty, IRZero{}}
    return IRExpr{ty, IRAggregate{elems}}
}

// OPUS-5.5: `[]T{a, b, c}` => the elements go into a backing [3]T (a local, or
// static storage when initialising a global, as for slicing an array
// temporary), and the slice is { &backing, 3 }. `[]T{}` is { nil, 0 }: there
// is no backing array, since a fixed size array can't be empty.
lower_slice_lit :: proc(fb: ^FnBuilder, e: SliceLit, gt: TypeId, ty: IRTypeId) -> IRExpr {
    l := fb.l
    if len(e.initialiser) == 0 do return IRExpr{ty, IRZero{}}

    elem_gt := get_type(gt).slice.type
    n := len(e.initialiser)
    arr_ty := lower_type(l, intern_type(Type{kind=.FixedSizeArray, fixed_size_array={type=elem_gt, size=n}}))

    values := lower_exprs_to(fb, e.initialiser, elem_gt) // OPUS-5.6: left to right
    backing := IRExpr{arr_ty, IRAggregate{values}}

    place: IRExpr
    if fb.is_global {
        place = global_backing(fb, arr_ty)
        emit(fb, IRAssign{source = fb.source, target = new_expr_from(place), value = backing})
    } else {
        tmp := new_local(fb, "$arr", arr_ty)
        emit(fb, IRLet{source = fb.source, local = tmp, init = backing})
        place = IRExpr{arr_ty, IRLocalRef{tmp}}
    }

    elems := make([]IRExpr, 2)
    elems[0] = IRExpr{l.t_ptr, IRAddrOf{new_expr_from(place)}}
    elems[1] = int_lit(l.t_i64, u64(n))
    return IRExpr{ty, IRAggregate{elems}}
}

// lambdas are lifted to their own IRFunction (no captures yet)
lower_fn_lit :: proc(fb: ^FnBuilder, e: FnLit, gt: TypeId, ty: IRTypeId, source: Span) -> IRExpr {
    l := fb.l
    name := fmt.aprintf("lambda%d", l.n_lambdas)
    l.n_lambdas += 1

    fn := IRFunction{
        source = source,
        name = name, symbol = mangle(l, fb.mod, name), mod = fb.mod,
        type = lower_fn_type(l, gt, .Gala), call_conv = .Gala, linkage = .Internal,
    }
    add_param_locals(l, &fn, gt, .Gala)
    append(&l.prog.fns, fn)
    fid := IRFnId(len(l.prog.fns) - 1)
    append(&l.lambdas, PendingLambda{id = fid, block = e.block, fty = gt, mod = fb.mod})
    return IRExpr{ty, IRFnRef{fid}}
}

lower_cast :: proc(fb: ^FnBuilder, target: ExprId, to_gt: TypeId, to: IRTypeId) -> IRExpr {
    from_gt := ir_expr_ty(fb.l, target)
    return convert_value(fb, lower_expr(fb, target), from_gt, to_gt, to)
}

// struct/slice/string/any -> same-shaped aggregate, field by field.
// The operand goes into a temp first: each field reads it once.
convert_aggregate :: proc(fb: ^FnBuilder, operand: IRExpr, from_gt, to_gt: TypeId, to: IRTypeId) -> IRExpr {
    l := fb.l

    // identical IR layout (string <-> []byte): the bits are already right
    if operand.type == to do return operand

    from_fields, _ := cast_fields(from_gt)
    to_fields, _   := cast_fields(to_gt)

    tmp := new_local(fb, "$cast", operand.type)
    stmts := make([]IRStmt, 1)
    stmts[0] = IRLet{local = tmp, init = operand}
    src := IRExpr{operand.type, IRLocalRef{tmp}}

    elems := make([]IRExpr, len(to_fields))
    for i in 0..<len(to_fields) {
        ff := from_fields[i].type
        tf := to_fields[i].type
        field := IRExpr{lower_type(l, ff), IRField{new_expr_from(src), u32(i)}}
        elems[i] = convert_value(fb, field, ff, tf, lower_type(l, tf))
    }
    value := IRExpr{to, IRAggregate{elems}}
    return IRExpr{to, IRSeq{stmts, new_expr_from(value)}}
}

// convert an already-lowered value from one gala type to another
convert_value :: proc(fb: ^FnBuilder, operand: IRExpr, from_gt, to_gt: TypeId, to: IRTypeId) -> IRExpr {
    if from_gt == to_gt do return operand

    if _, a := cast_fields(from_gt); a {
        if _, b := cast_fields(to_gt); b {
            return convert_aggregate(fb, operand, from_gt, to_gt, to)
        }
    }

    from_gt := repr_type(from_gt)
    to_gt := repr_type(to_gt)

    from_f, to_f := is_float(from_gt), is_float(to_gt)
    from_i := is_integer(from_gt) || is_byte_like(from_gt)
    to_i   := is_integer(to_gt)   || is_byte_like(to_gt)
    kind: IRConvKind

    switch {
    case from_i && to_i:
        fs, ts := type_size(from_gt), type_size(to_gt)
        if fs == ts do return IRExpr{to, operand.kind} // same width: retag
        if fs > ts  do kind = .Trunc
        else        do kind = .SExt if is_integer_signed(from_gt) else .ZExt
    case from_i && to_f:
        kind = .SIToFP if is_integer_signed(from_gt) else .UIToFP
    case from_f && to_i:
        kind = .FPToSI if is_integer_signed(to_gt) else .FPToUI
    case from_f && to_f:
        kind = .FPExt if type_size(to_gt) > type_size(from_gt) else .FPTrunc
    case is_pointer(from_gt) && is_pointer(to_gt):
        return IRExpr{to, operand.kind} // opaque pointers
    case get_type(from_gt).kind == .Function && is_pointer(to_gt):
        return IRExpr{to, operand.kind} // both are ptr in the IR
    case is_pointer(from_gt) && to_i:
        kind = .PtrToInt
    case from_i && is_pointer(to_gt):
        kind = .IntToPtr
    case from_i && is_bool(to_gt):
        kind = .IntToBool
    case is_bool(from_gt) && to_i:
        kind = .ZExt
    case:
        debugln(tts(from_gt), tts(to_gt))
        gala_panic("lower_cast: unsupported (checker should have rejected)")
    }
    return IRExpr{to, IRConvert{kind, new_expr_from(operand)}}
}


// Gala variadics: `..T` arrives as a []T (effective_variadic_ty), so the extra
// args go into a stack array and the callee gets { ptr, n }. The array is a
// local of the caller, so the slice is only valid for the duration of the call.
// It's built inside an IRSeq so it's evaluated at the arg's position.
lower_variadic_pack :: proc(fb: ^FnBuilder, eff: TypeId, ids: []ExprId) -> IRExpr {
    l := fb.l
    et := get_type(eff)
    if et.kind != .Slice do gala_panic("effective variadic type of a gala fn must be a slice", et.kind)
    slice_ty := lower_type(l, eff)

    elems := make([]IRExpr, 2)
    if len(ids) == 0 {
        elems[0] = IRExpr{l.t_ptr, IRNullPtr{}}
        elems[1] = int_lit(l.t_i64, 0)
        return IRExpr{slice_ty, IRAggregate{elems}}
    }

    elem_gt := et.slice.type // the variadic's element type (may be any)
    elem_ty := lower_type(l, elem_gt)
    items := lower_exprs_to(fb, ids, elem_gt) // OPUS-5.6: left to right

    arr_ty  := add_ir_type(l, IRArray{elem = elem_ty, count = u64(len(ids))})
    backing := new_local(fb, "$va", arr_ty)
    stmts := make([]IRStmt, 1)
    stmts[0] = IRLet{local = backing, init = IRExpr{arr_ty, IRAggregate{items}}}

    place := IRExpr{arr_ty, IRLocalRef{backing}}
    elems[0] = IRExpr{l.t_ptr, IRAddrOf{new_expr_from(place)}}
    elems[1] = int_lit(l.t_i64, u64(len(ids)))
    value := IRExpr{slice_ty, IRAggregate{elems}}
    return IRExpr{slice_ty, IRSeq{stmts, new_expr_from(value)}}
}

// C variadics: extra args are passed as they are, after C's default argument
// promotions (float -> double, small ints and bool -> int)
lower_c_vararg :: proc(fb: ^FnBuilder, id: ExprId) -> IRExpr {
    l := fb.l
    gt := ir_expr_ty(l, id)
    e := lower_expr(fb, id)

    #partial switch get_type(repr_type(gt)).kind {
    case .Flt32:
        return IRExpr{l.t_f64, IRConvert{.FPExt, new_expr_from(e)}}
    case .Int_8, .Int16:
        return IRExpr{l.t_i32, IRConvert{.SExt, new_expr_from(e)}}
    case .UInt_8, .UInt16, .Byte, .Rune, .Bool:
        return IRExpr{l.t_i32, IRConvert{.ZExt, new_expr_from(e)}}
    }
    return e
}

// OPUS-5.5: rewritten for the three VariantRead modes (was the {ok, value} pair).
// Snapshot exactly once, even for calls. The load must stay inside the branch.
// IRSeq keeps the entire operation inside short-circuit and loop expressions.
// OPUS-5.5: 
// OPUS-5.5: .Known    payload, no test (the caller already tested the tag)
// OPUS-5.5: .With_Ok  $p = zero; if tag == k { $p = {payload, true} }; $p
// OPUS-5.5: .Assert   if tag != k { panic("file:line:col: ...") }; payload
lower_tagged_projection :: proc(fb: ^FnBuilder, id: ExprId, base: IRExpr, gt: TypeId, e: FieldAccess, result_ty: IRTypeId) -> IRExpr { // OPUS-5.5
    l := fb.l
    fields := get_type(gt).structure.fields
    variants := get_type(fields[1].type).union_fields
    index, found := find_field(variants, e.field) // OPUS-5.5
    if !found do gala_panic("Missing checked tagged union field", e.field) // OPUS-5.5
    value_ty := lower_type(l, variants[index].type) // OPUS-5.5

    if e.variant_read == .Known { // OPUS-5.5
        storage := IRExpr{lower_type(l, fields[1].type), IRField{new_expr_from(base), 1}} // OPUS-5.5
        return union_field_ref(fb, storage, value_ty) // OPUS-5.5
    } // OPUS-5.5

    // OPUS-5.5: the old $projection local, its result and the tag match moved
    // into the .With_Ok branch below; the lines here are unchanged.
    src := new_local(fb, "$tagged", base.type)
    snapshot := IRExpr{base.type, IRLocalRef{src}}
    tag_ty := lower_type(l, fields[0].type)
    tag := IRExpr{tag_ty, IRField{new_expr_from(snapshot), 0}}
    expected := enum_const(tag_ty, i64(index))
    storage := IRExpr{lower_type(l, fields[1].type), IRField{new_expr_from(snapshot), 1}}
    payload := union_field_ref(fb, storage, value_ty) // OPUS-5.5

    if e.variant_read == .With_Ok { // OPUS-5.5
        dst := new_local(fb, "$projection", result_ty) // OPUS-5.5
        result := IRExpr{result_ty, IRLocalRef{dst}} // OPUS-5.5
        matches := IRExpr{l.t_bool, IRBinary{.Eq, new_expr_from(tag), new_expr_from(expected)}} // OPUS-5.5
        pair := make([]IRExpr, 2) // OPUS-5.5
        pair[0] = payload // OPUS-5.5
        pair[1] = IRExpr{l.t_bool, IRBoolLit{true}} // OPUS-5.5
        hit := make([]IRStmt, 1) // OPUS-5.5
        hit[0] = IRAssign{target=new_expr_from(result), value=IRExpr{result_ty, IRAggregate{pair}}} // OPUS-5.5
        steps := make([]IRStmt, 3) // OPUS-5.5
        steps[0] = IRLet{local=src, init=base} // OPUS-5.5
        steps[1] = IRLet{local=dst, init=IRExpr{result_ty, IRZero{}}} // OPUS-5.5
        steps[2] = IRIf{cond=matches, then_body=hit} // OPUS-5.5
        return IRExpr{result_ty, IRSeq{steps, new_expr_from(result)}} // OPUS-5.5
    } // OPUS-5.5

    // OPUS-5.5: .Assert
    span := get_span(id) // OPUS-5.5
    line, col := span_line_col(span) // OPUS-5.5
    message := fmt.aprintf("%s:%d:%d: panic: %s holds another variant, not .%s", // OPUS-5.5
        span.file_name, line, col, tts(gt), e.field) // OPUS-5.5
    wrong := IRExpr{l.t_bool, IRBinary{.Ne, new_expr_from(tag), new_expr_from(expected)}} // OPUS-5.5
    fail := make([]IRStmt, 1) // OPUS-5.5
    fail[0] = IRPanic{message = message} // OPUS-5.5
    steps := make([]IRStmt, 2) // OPUS-5.5
    steps[0] = IRLet{local=src, init=base}
    steps[1] = IRIf{cond=wrong, then_body=fail} // OPUS-5.5: no longer recorded for a gate here
    return IRExpr{value_ty, IRSeq{steps, new_expr_from(payload)}}
}

// OPUS-5.5: one-based line and byte column of a span's start, for runtime messages.
span_line_col :: proc(span: Span) -> (line, col: int) {
    src := get_ctx().files[span.file_name]
    at := clamp(span.start, 0, len(src))
    line, col = 1, 1
    for i in 0..<at {
        if src[i] == '\n' { line += 1; col = 1 } else { col += 1 }
    }
    return
}

