package main

import "core:fmt"
import "core:os"
import "core:path/filepath"
import "core:strings"

// C backend over the IR. Needs GNU C (statement expressions, __builtin_memcpy),
// so gcc/clang only.
//
// Conventions:
//  - ints are emitted as UNSIGNED fixed-width types; signed ops cast to the
//    signed type of the same width (the IR keeps signedness in the ops)
//  - ptr -> void*, bool -> bool, fixed arrays -> struct { T v[N]; }
//  - locals/params are l0, l1, ...; struct fields are f0, f1, ...
//  - IRSeq -> ({ stmts; value; })
//  - gala `main` is emitted as gala_main plus a real C `int main`
//  - the type table is gala_type_info[], entry i = type index i

// field order of the builtin TypeInfo / TypeField structs (base_mod).
// change these if you reorder the fields there
TI_NAME, TI_KIND, TI_SIZE, TI_ELEM, TI_COUNT, TI_FIELDS :: 0, 1, 2, 3, 4, 5
TF_NAME, TF_TYPE, TF_OFFSET                             :: 0, 1, 2

CCSource :: struct {
    path: string,
    starts: []int,
    size: int,
}

CCGen :: struct {
    debug_lines: bool,
    c_path: string,
    sources: map[string]CCSource,
    active: Span,
    mapped: bool,
    scanned, newlines: int,
    p:    ^IRProgram,
    sb:   strings.Builder,
    fn:   ^IRFunction,
    ind:  int,
    tmp:  int,
    done: []bool, // type definitions already written
}

cc_ws :: proc(g: ^CCGen, s: string) { strings.write_string(&g.sb, s) }
cc_wf :: proc(g: ^CCGen, format: string, args: ..any) { fmt.sbprintf(&g.sb, format, ..args) }
cc_pad :: proc(g: ^CCGen, source: Span) {
    if source.file_name != "" do g.active = source
    cc_source_line(g, g.active)
    for _ in 0..<g.ind do strings.write_string(&g.sb, "    ")
}

// ===========================================================================
// Types
// ===========================================================================

cc_type :: proc(g: ^CCGen, id: IRTypeId) -> string {
    switch t in g.p.types[id] {
    case IRVoid:  return "void"
    case IRBool:  return "bool"
    case IRInt:
        switch t.bits {
        case 8:  return "uint8_t"
        case 16: return "uint16_t"
        case 32: return "uint32_t"
        }
        return "uint64_t"
    case IRFloat: return "float" if t.bits == 32 else "double"
    case IRPtr, IRFnType: return "void*"
    case IRStruct, IRBlob, IRArray: return fmt.aprintf("T%d", int(id))
    }
    return "void"
}

// signed twin of an int type, for signed div/rem/compare/shift/extend
cc_stype :: proc(g: ^CCGen, id: IRTypeId) -> string {
    if t, ok := g.p.types[id].(IRInt); ok {
        switch t.bits {
        case 8:  return "int8_t"
        case 16: return "int16_t"
        case 32: return "int32_t"
        }
    }
    return "int64_t"
}

cc_is_void :: proc(g: ^CCGen, id: IRTypeId) -> bool {
    _, ok := g.p.types[id].(IRVoid)
    return ok
}

cc_is_aggregate :: proc(g: ^CCGen, id: IRTypeId) -> bool {
    #partial switch _ in g.p.types[id] {
    case IRStruct, IRBlob, IRArray: return true
    }
    return false
}

// definitions go out dependencies first (by-value members). pointers are
// void*, so recursive structs never cycle
cc_type_def :: proc(g: ^CCGen, id: IRTypeId) {
    if g.done[id] do return
    g.done[id] = true

    switch t in g.p.types[id] {
    case IRStruct:
        for f in t.fields do cc_type_def(g, f)
        cc_wf(g, "// %s\n", t.name)
        cc_wf(g, "struct T%d ", int(id))
        cc_ws(g, "{\n")
        if len(t.fields) == 0 do cc_ws(g, "    char _e;\n")
        for f, i in t.fields {
            cc_wf(g, "    %s f%d;\n", cc_type(g, f), i)
        }
        cc_ws(g, "};\n")
    case IRArray:
        cc_type_def(g, t.elem)
        cc_wf(g, "struct T%d ", int(id))
        cc_ws(g, "{ ")
        cc_wf(g, "%s v[%d]; ", cc_type(g, t.elem), max(t.count, 1))
        cc_ws(g, "};\n")
    case IRBlob:
        cc_wf(g, "struct T%d ", int(id))
        cc_ws(g, "{ ")
        cc_wf(g, "_Alignas(%d) uint8_t v[%d]; ", max(t.align, 1), max(t.size, 1))
        cc_ws(g, "};\n")
    case IRVoid, IRBool, IRInt, IRFloat, IRPtr, IRFnType:
    }
}

// ===========================================================================
// Expressions
// ===========================================================================

cc_fn_sym :: proc(g: ^CCGen, id: IRFnId) -> string {
    s := g.p.fns[id].symbol
    return "gala_main" if s == "main" else s
}

cc_cstring :: proc(g: ^CCGen, s: string) {
    for i in 0..<len(s) {
        b := s[i]
        switch {
        case b == '"':             cc_ws(g, "\\\"")
        case b == '\\':            cc_ws(g, "\\\\")
        case b == '?':             cc_ws(g, "\\?") // dodge trigraphs
        case b >= 32 && b < 127:   strings.write_byte(&g.sb, b)
        case:                      cc_wf(g, "\\%03o", int(b))
        }
    }
}

// A directive applies to the next physical line. IRSeq can start mid-expression.
cc_directive :: proc(g: ^CCGen, path: string, line: int) {
    buf := strings.to_string(g.sb)
    if len(buf) > 0 && buf[len(buf)-1] != '\n' do cc_ws(g, "\n")
    cc_wf(g, "#line %d \"", line)
    cc_cstring(g, path)
    cc_ws(g, "\"\n")
}

// Restore the actual C line for generated code. Scan each output byte at most once.
cc_generated_line :: proc(g: ^CCGen) {
    if !g.mapped do return
    buf := strings.to_string(g.sb)
    for i in g.scanned..<len(buf) {
        if buf[i] == '\n' do g.newlines += 1
    }
    g.scanned = len(buf)
    extra := 0
    if len(buf) > 0 && buf[len(buf)-1] != '\n' do extra = 1
    cc_directive(g, g.c_path, g.newlines + extra + 2)
    g.mapped = false
}

// Span offsets are bytes. Index each source once and find the last line start
// at or before the offset, even when lowering visits statements out of order.
cc_source_line :: proc(g: ^CCGen, span: Span) {
    if !g.debug_lines do return
    file := span.file_name
    if file == "" || file == BUILTIN_FILE {
        cc_generated_line(g)
        return
    }
    info, known := g.sources[file]
    if !known {
        src, ok := get_ctx().files[file]
        if !ok {
            cc_generated_line(g)
            return
        }
        starts: [dynamic]int
        append(&starts, 0)
        for i in 0..<len(src) {
            if src[i] == '\n' do append(&starts, i+1)
        }
        path, err := filepath.abs(file)
        if err != nil do path = file
        info = CCSource{path, starts[:], len(src)}
        g.sources[file] = info
    }
    if span.start < 0 || span.start > info.size {
        cc_generated_line(g)
        return
    }
    lo, hi := 0, len(info.starts)
    for lo < hi {
        mid := lo + (hi-lo)/2
        if info.starts[mid] <= span.start {
            lo = mid + 1
        } else {
            hi = mid
        }
    }
    cc_directive(g, info.path, lo)
    g.mapped = true
}

// ((res)((lc)(l) op (rc)(r)))   lc/rc are optional operand casts
cc_bin :: proc(g: ^CCGen, res, lc, op, rc: string, l, r: ^IRExpr) {
    cc_wf(g, "((%s)(", res)
    if lc != "" do cc_wf(g, "(%s)", lc)
    cc_ws(g, "(")
    cc_expr(g, l^)
    cc_wf(g, ") %s ", op)
    if rc != "" do cc_wf(g, "(%s)", rc)
    cc_ws(g, "(")
    cc_expr(g, r^)
    cc_ws(g, ")))")
}

cc_expr :: proc(g: ^CCGen, e: IRExpr) {
    ty := cc_type(g, e.type)

    switch k in e.kind {
    case IRIntLit:   cc_wf(g, "((%s)%dULL)", ty, k.value)
    case IRFloatLit: cc_wf(g, "((%s)%v)", ty, k.value)
    case IRBoolLit:  cc_wf(g, "((bool)%d)", 1 if k.value else 0)
    case IRStrLit:
        // string/slice struct { ptr, len }
        cc_ws(g, "((")
        cc_ws(g, ty)
        cc_ws(g, ")")
        cc_ws(g, "{ (void*)\"")
        cc_cstring(g, k.bytes)
        cc_wf(g, "\", %d ", len(k.bytes))
        cc_ws(g, "})")
    case IRNullPtr:  cc_ws(g, "((void*)0)")
    case IRZero:
        cc_wf(g, "((%s)", ty)
        if cc_is_aggregate(g, e.type) {
            cc_ws(g, "{ 0 })")
        } else {
            cc_ws(g, "0)")
        }
    case IRLocalRef:  cc_wf(g, "l%d", int(k.id))
    case IRGlobalRef: cc_ws(g, g.p.globals[k.id].symbol)
    case IRFnRef:     cc_wf(g, "((void*)%s)", cc_fn_sym(g, k.id))

    case IRDeref:
        cc_ws(g, "(*(")
        cc_ws(g, ty)
        cc_ws(g, "*)(")
        cc_expr(g, k.ptr^)
        cc_ws(g, "))")
    case IRField:
        cc_ws(g, "(")
        cc_expr(g, k.base^)
        cc_wf(g, ").f%d", int(k.index))
    case IRIndex:
        cc_ws(g, "(")
        cc_expr(g, k.base^)
        cc_ws(g, ").v[")
        cc_expr(g, k.index^)
        cc_ws(g, "]")
    case IRAddrOf:
        cc_ws(g, "((void*)&(")
        cc_expr(g, k.place^)
        cc_ws(g, "))")

    case IRTypeInfoRef:
        // pointer to entry `index` of the type table
        cc_ws(g, "((void*)&gala_type_info[(uint64_t)(")
        cc_expr(g, k.index^)
        cc_ws(g, ")])")

    case IRUnary:
        switch k.op {
        case .Neg:    cc_wf(g, "((%s)(0u - (", ty)
        case .FNeg:   cc_wf(g, "((%s)(-(", ty)
        case .Not:    cc_ws(g, "((bool)(!(")
        case .BitNot: cc_wf(g, "((%s)(~(", ty)
        }
        cc_expr(g, k.operand^)
        cc_ws(g, ")))")

    case IRBinary:
        ot := cc_type(g, k.lhs.type)
        st := cc_stype(g, k.lhs.type)
        l, r := k.lhs, k.rhs
        switch k.op {
        case .Add:  cc_bin(g, ty, "", "+", "", l, r)
        case .Sub:  cc_bin(g, ty, "", "-", "", l, r)
        case .Mul:  cc_bin(g, ty, "", "*", "", l, r)
        case .FAdd: cc_bin(g, ty, "", "+", "", l, r)
        case .FSub: cc_bin(g, ty, "", "-", "", l, r)
        case .FMul: cc_bin(g, ty, "", "*", "", l, r)
        case .FDiv: cc_bin(g, ty, "", "/", "", l, r)
        case .SDiv: cc_bin(g, ty, st, "/", st, l, r)
        case .UDiv: cc_bin(g, ty, ot, "/", ot, l, r)
        case .SRem: cc_bin(g, ty, st, "%", st, l, r)
        case .URem: cc_bin(g, ty, ot, "%", ot, l, r)
        case .And:  cc_bin(g, ty, "", "&", "", l, r)
        case .Or:   cc_bin(g, ty, "", "|", "", l, r)
        case .Xor:  cc_bin(g, ty, "", "^", "", l, r)
        case .Shl:  cc_bin(g, ty, ot, "<<", "", l, r)
        case .AShr: cc_bin(g, ty, st, ">>", "", l, r)
        case .LShr: cc_bin(g, ty, ot, ">>", "", l, r)
        case .Eq:   cc_bin(g, "bool", "", "==", "", l, r)
        case .Ne:   cc_bin(g, "bool", "", "!=", "", l, r)
        case .SLt:  cc_bin(g, "bool", st, "<",  st, l, r)
        case .SLe:  cc_bin(g, "bool", st, "<=", st, l, r)
        case .SGt:  cc_bin(g, "bool", st, ">",  st, l, r)
        case .SGe:  cc_bin(g, "bool", st, ">=", st, l, r)
        case .ULt:  cc_bin(g, "bool", ot, "<",  ot, l, r)
        case .ULe:  cc_bin(g, "bool", ot, "<=", ot, l, r)
        case .UGt:  cc_bin(g, "bool", ot, ">",  ot, l, r)
        case .UGe:  cc_bin(g, "bool", ot, ">=", ot, l, r)
        case .FEq:  cc_bin(g, "bool", "", "==", "", l, r)
        case .FNe:  cc_bin(g, "bool", "", "!=", "", l, r)
        case .FLt:  cc_bin(g, "bool", "", "<",  "", l, r)
        case .FLe:  cc_bin(g, "bool", "", "<=", "", l, r)
        case .FGt:  cc_bin(g, "bool", "", ">",  "", l, r)
        // ASTRA-6.2 FIX: Evaluate strings once and compare their full lengths, including embedded zeros,
        case .StrEq, .StrNe:
            if k.op == .StrNe do cc_ws(g, "(!")
            cc_ws(g, "({ ")
            cc_wf(g, "%s __gala_lhs = ", ot)
            cc_expr(g, l^)
            cc_wf(g, "; %s __gala_rhs = ", ot)
            cc_expr(g, r^)
            cc_ws(g, "; __gala_lhs.f1 == __gala_rhs.f1 && (!__gala_lhs.f1 || __builtin_memcmp(__gala_lhs.f0, __gala_rhs.f0, __gala_lhs.f1) == 0); })")
            if k.op == .StrNe do cc_ws(g, ")")
        case .FGe:  cc_bin(g, "bool", "", ">=", "", l, r)
        }

    case IRLogical:
        cc_ws(g, "((bool)((")
        cc_expr(g, k.lhs^)
        cc_ws(g, ")")
        cc_ws(g, " && " if k.is_and else " || ")
        cc_ws(g, "(")
        cc_expr(g, k.rhs^)
        cc_ws(g, ")))")

    case IRSelect: // OPUS-5.5: C's own `?:`
        cc_ws(g, "((")
        cc_expr(g, k.cond^)
        cc_ws(g, ") ? (")
        cc_expr(g, k.then_value^)
        cc_ws(g, ") : (")
        cc_expr(g, k.else_value^)
        cc_ws(g, "))")

    case IRPtrOffset:
        // ptr + idx * sizeof(elem); the index is sign-extended (OPUS-5.6: was +/-)
        cc_ws(g, "((void*)((uint8_t*)(")
        cc_expr(g, k.ptr^)
        cc_ws(g, ") + ") // OPUS-5.6: no pointer subtraction any more
        cc_wf(g, "(int64_t)(%s)(", cc_stype(g, k.index.type))
        cc_expr(g, k.index^)
        cc_wf(g, ") * (int64_t)sizeof(%s)))", cc_type(g, k.elem))

    case IRConvert:
        src := k.operand.type
        switch k.kind {
        case .Trunc, .ZExt, .FPTrunc, .FPExt, .FPToUI, .UIToFP:
            cc_wf(g, "((%s)(", ty)
            cc_expr(g, k.operand^)
            cc_ws(g, "))")
        case .SExt, .SIToFP:
            cc_wf(g, "((%s)(%s)(", ty, cc_stype(g, src))
            cc_expr(g, k.operand^)
            cc_ws(g, "))")
        case .FPToSI:
            cc_wf(g, "((%s)(%s)(", ty, cc_stype(g, e.type))
            cc_expr(g, k.operand^)
            cc_ws(g, "))")
        case .PtrToInt:
            cc_wf(g, "((%s)(uintptr_t)(", ty)
            cc_expr(g, k.operand^)
            cc_ws(g, "))")
        case .IntToPtr:
            cc_ws(g, "((void*)(uintptr_t)(")
            cc_expr(g, k.operand^)
            cc_ws(g, "))")
        case .IntToBool:
            cc_ws(g, "((bool)((")
            cc_expr(g, k.operand^)
            cc_ws(g, ") != 0))")
        case .Bitcast:
            n := g.tmp
            g.tmp += 1
            cc_ws(g, "({ ")
            cc_wf(g, "%s bc%d_s = ", cc_type(g, src), n)
            cc_expr(g, k.operand^)
            cc_wf(g, "; %s bc%d_d; ", ty, n)
            cc_wf(g, "__builtin_memcpy(&bc%d_d, &bc%d_s, sizeof(bc%d_d)); bc%d_d; ", n, n, n, n)
            cc_ws(g, "})")
        }

    case IRAggregate:
        _, is_arr := g.p.types[e.type].(IRArray)
        cc_ws(g, "((")
        cc_ws(g, ty)
        cc_ws(g, ")")
        cc_ws(g, "{ ")
        if is_arr do cc_ws(g, "{ ")
        if len(k.elems) == 0 do cc_ws(g, "0")
        for el, i in k.elems {
            if i > 0 do cc_ws(g, ", ")
            cc_expr(g, el)
        }
        if is_arr do cc_ws(g, " }")
        cc_ws(g, " })")

    case IRCall:
        if id, ok := k.direct.?; ok {
            cc_ws(g, cc_fn_sym(g, id))
        } else {
            // cast the callee to a function pointer type built from the call site
            cc_wf(g, "((%s(*)(", ty)
            if len(k.args) == 0 do cc_ws(g, "void")
            // ASTRA-6.2 FIX: Emit the declared variadic prototype for indirect extern calls,
            count := len(k.args)
            fixed, c_varargs := k.c_variadic_fixed.?
            if c_varargs do count = fixed
            for a, i in k.args[:count] {
                if i > 0 do cc_ws(g, ", ")
                cc_ws(g, cc_type(g, a.type))
            }
            // ASTRA-6.2 FIX: Mark the indirect C call as variadic for the target ABI,
            if c_varargs do cc_ws(g, ", ...")
            cc_ws(g, "))(")
            cc_expr(g, k.indirect^)
            cc_ws(g, "))")
        }
        cc_ws(g, "(")
        for a, i in k.args {
            if i > 0 do cc_ws(g, ", ")
            cc_expr(g, a)
        }
        cc_ws(g, ")")

    case IRSeq:
        cc_ws(g, "({ ")
        saved := g.ind
        g.ind = 0
        for s in k.stmts do cc_stmt(g, s)
        g.ind = saved
        cc_source_line(g, g.active)
        cc_expr(g, k.value^)
        cc_ws(g, "; })")
    }
}

// ===========================================================================
// Statements
// ===========================================================================

cc_stmts :: proc(g: ^CCGen, stmts: []IRStmt) {
    g.ind += 1
    for s in stmts do cc_stmt(g, s)
    g.ind -= 1
}

cc_stmt :: proc(g: ^CCGen, s: IRStmt) {
    // Synthetic statements inside a GNU statement expression inherit its location.
    previous := g.active
    defer g.active = previous
    switch v in s {
    case IRLet:
        // locals are declared at the top of the function
        if init, ok := v.init.?; ok {
            cc_pad(g, v.source)
            cc_wf(g, "l%d = ", int(v.local))
            cc_expr(g, init)
            cc_ws(g, ";\n")
        }
    case IRAssign:
        cc_pad(g, v.source)
        cc_expr(g, v.target^)
        cc_ws(g, " = ")
        cc_expr(g, v.value)
        cc_ws(g, ";\n")
    case IRExprStmt:
        cc_pad(g, v.source)
        cc_ws(g, "(void)(")
        cc_expr(g, v.expr)
        cc_ws(g, ");\n")
    case IRReturn:
        cc_pad(g, v.source)
        cc_ws(g, "return")
        if e, ok := v.value.?; ok {
            cc_ws(g, " ")
            cc_expr(g, e)
        }
        cc_ws(g, ";\n")
    case IRIf:
        cc_pad(g, v.source)
        cc_ws(g, "if (")
        cc_expr(g, v.cond)
        cc_ws(g, ") {\n")
        cc_stmts(g, v.then_body)
        if len(v.else_body) > 0 {
            cc_pad(g, v.source)
            cc_ws(g, "} else {\n")
            cc_stmts(g, v.else_body)
        }
        cc_pad(g, v.source)
        cc_ws(g, "}\n")
    case IRLoop:
        // for (;;) { if (!cond) break; body; Lc: ; step }  Lb: ;
        cc_pad(g, v.source)
        cc_ws(g, "for (;;) {\n")
        g.ind += 1
        if c, ok := v.cond.?; ok {
            cc_pad(g, v.source)
            cc_ws(g, "if (!(")
            cc_expr(g, c)
            cc_ws(g, ")) break;\n")
        }
        g.ind -= 1
        cc_stmts(g, v.body)
        g.ind += 1
        cc_pad(g, v.source)
        cc_wf(g, "L%d_cont: ;\n", int(v.id))
        g.ind -= 1
        cc_stmts(g, v.step)
        cc_pad(g, v.source)
        cc_ws(g, "}\n")
        cc_pad(g, v.source)
        cc_wf(g, "L%d_brk: ;\n", int(v.id))
    // ASTRA-6.2 Named branches exit at the same kind of C label as loop breaks.
    case IRBranchEnd:
        cc_pad(g, v.source)
        cc_wf(g, "L%d_brk: ;\n", int(v.id))
    case IRBreak:
        cc_pad(g, v.source)
        cc_wf(g, "goto L%d_brk;\n", int(v.loop))
    case IRContinue:
        cc_pad(g, v.source)
        cc_wf(g, "goto L%d_cont;\n", int(v.loop))
    case IRPanic: // OPUS-5.5: see GALA_RT_PRELUDE
        cc_pad(g, v.source)
        cc_ws(g, "gala_rt_panic(\"")
        cc_cstring(g, v.message)
        cc_wf(g, "\\n\", %d);\n", len(v.message) + 1)
    }
}

// OPUS-5.5: the runtime support the compiler's own checks need (IRPanic).
// No #include and C-private names, so it can't clash with the program's own
// `extern fn write` / `extern fn exit`. The asm labels name the C library's
// symbols directly; __USER_LABEL_PREFIX__ adds the `_` that macOS needs.
GALA_RT_PRELUDE :: `#define GALA_RT_STR2(x) #x
#define GALA_RT_STR(x) GALA_RT_STR2(x)
#define GALA_RT_SYM(name) GALA_RT_STR(__USER_LABEL_PREFIX__) name
#if defined(_WIN32)
extern int gala_rt_write(int, const void *, unsigned int) __asm__(GALA_RT_SYM("_write"));
#else
extern long gala_rt_write(int, const void *, unsigned long) __asm__(GALA_RT_SYM("write"));
#endif
extern void gala_rt_exit(int) __asm__(GALA_RT_SYM("exit")) __attribute__((noreturn));
__attribute__((unused, noreturn)) static void gala_rt_panic(const char *msg, unsigned long len) {
    gala_rt_write(2, msg, len);
    gala_rt_exit(1);
}

`

// ===========================================================================
// Type table
// ===========================================================================

// { .f0 = (void*)"text", .f1 = n }   (string / slice layout)
cc_str_init :: proc(g: ^CCGen, s: string) {
    cc_ws(g, "{ .f0 = (void*)\"")
    cc_cstring(g, s)
    cc_wf(g, "\", .f1 = %d }}", len(s))
}

// One TypeField array per struct entry, then gala_type_info[]. Both are laid
// out with the lowered TypeInfo / TypeField structs, so gala reads them as is.
cc_type_table :: proc(g: ^CCGen) {
    p  := g.p
    ti := int(p.type_info_ty)
    tf := int(p.type_field_ty)

    for info, i in p.type_info {
        if len(info.fields) == 0 do continue
        cc_wf(g, "static T%d gala_tf_%d[%d] = {{\n", tf, i, len(info.fields))
        for f, j in info.fields {
            cc_wf(g, "    {{ .f%d = ", TF_NAME)
            cc_str_init(g, f.name)
            off: string
            switch info.kind {
            case u32(TypeInfoKind.Struct):
                off = fmt.aprintf("(uint64_t)__builtin_offsetof(T%d, f%d)", int(info.ir), j)
            case u32(TypeInfoKind.Enum):
                off = fmt.aprintf("%dULL", f.offset) // the variant's value
            case u32(TypeInfoKind.TaggedUnion): // OPUS-5.5: every variant starts at the payload (field 1)
                off = fmt.aprintf("(uint64_t)__builtin_offsetof(T%d, f1)", int(info.ir))
            case:
                off = "0ULL" // union members
            }
            cc_wf(g, ", .f%d = %dULL, .f%d = %s }},\n", TF_TYPE, f.type, TF_OFFSET, off)
        }
        cc_ws(g, "};\n")
    }

    cc_wf(g, "static T%d gala_type_info[%d] = {{\n", ti, max(len(p.type_info), 1))
    for info, i in p.type_info {
        cc_wf(g, "    [%d] = {{ .f%d = ", i, TI_NAME)
        cc_str_init(g, info.name)
        cc_wf(g, ", .f%d = %dULL, .f%d = %s, .f%d = %dULL, .f%d = %dULL, ",
            TI_KIND, info.kind, TI_SIZE, cc_size_expr(g, info), TI_ELEM, info.elem, TI_COUNT, info.count)
        if len(info.fields) == 0 {
            cc_wf(g, ".f%d = {{ .f0 = (void*)0, .f1 = 0 }}", TI_FIELDS)
        } else {
            cc_wf(g, ".f%d = {{ .f0 = (void*)gala_tf_%d, .f1 = %d }}", TI_FIELDS, i, len(info.fields))
        }
        cc_ws(g, " },\n")
    }
    cc_ws(g, "};\n\n")
}

// ===========================================================================
// Functions and globals
// ===========================================================================

cc_fn_sig :: proc(g: ^CCGen, id: IRFnId, names: bool) {
    fn := &g.p.fns[id]
    ft := g.p.types[fn.type].(IRFnType)

    _, has_body := fn.body.?
    if !has_body {
        cc_ws(g, "extern ")
    } else {
        switch fn.linkage {
        case .Internal:    cc_ws(g, "static ")
        case .LinkOnceOdr: cc_ws(g, "__attribute__((weak)) ")
        case .External:
        }
    }
    cc_wf(g, "%s %s(", cc_type(g, ft.ret), cc_fn_sym(g, id))
    if len(ft.params) == 0 {
        if ft.variadic do gala_panic("C variadic function requires at least one fixed parameter")
        cc_ws(g, "void")
    } else {
        for p, i in ft.params {
            if i > 0 do cc_ws(g, ", ")
            cc_ws(g, cc_type(g, p))
            if names do cc_wf(g, " l%d", i)
        }

        if ft.variadic do cc_ws(g, ", ...")
    }
    cc_ws(g, ")")
}

cc_fn_def :: proc(g: ^CCGen, id: IRFnId) {
    fn := &g.p.fns[id]
    body, ok := fn.body.?
    if !ok do return
    g.fn = fn
    ft := g.p.types[fn.type].(IRFnType)

    cc_source_line(g, fn.source)
    cc_fn_sig(g, id, true)
    cc_ws(g, " {\n")
    g.ind = 1
    for j in len(ft.params)..<len(fn.locals) {
        lt := fn.locals[j].type
        if cc_is_void(g, lt) do continue
        cc_pad(g, fn.source)
        cc_wf(g, "%s l%d; // %s\n", cc_type(g, lt), j, fn.locals[j].name)
    }
    g.active = {}
    for s in body do cc_stmt(g, s)
    g.ind = 0
    end := fn.source
    end.start = max(end.start, end.end - 1)
    cc_source_line(g, end)
    cc_ws(g, "}\n\n")
    cc_generated_line(g)
    g.fn = nil
}

// helper
cc_size_expr :: proc(g: ^CCGen, info: IRTypeInfo) -> string {
    if cc_is_void(g, info.ir) do return "0ULL"
    return fmt.aprintf("(uint64_t)sizeof(%s)", cc_type(g, info.ir))
}

// ===========================================================================
// Entry point
// ===========================================================================

// ASTRA-6.2 Check the selected pointer width against the C toolchain.
emit_c :: proc(prog: IRProgram, path := "out.c", debug_lines := false) {
    p := prog
    g := CCGen{p = &p, sb = strings.builder_make(), debug_lines = debug_lines, c_path = path}
    g.done = make([]bool, len(p.types))

    cc_ws(&g, "// generated by galac\n")
    cc_ws(&g, "#include <stdint.h>\n#include <stdbool.h>\n\n")
    cc_wf(&g, "_Static_assert(sizeof(void*) == %d, \"Gala target pointer width mismatch\");\n", compilation_word_bytes)
    cc_ws(&g, GALA_RT_PRELUDE) // OPUS-5.5

    // types
    for t, i in p.types {
        #partial switch _ in t {
        case IRStruct, IRBlob, IRArray:
            cc_wf(&g, "typedef struct T%d T%d;\n", i, i)
        }
    }
    cc_ws(&g, "\n")
    for _, i in p.types do cc_type_def(&g, IRTypeId(i))
    cc_ws(&g, "\n")

    // prototypes
    for _, i in p.fns {
        cc_fn_sig(&g, IRFnId(i), false)
        cc_ws(&g, ";\n")
    }
    cc_ws(&g, "\n")

    // type table (before bodies: type_info() points into it)
    cc_type_table(&g)

    // forward declarations, so initialisers can point at globals defined later
    for &gl in p.globals {
        if gl.linkage != .Internal do continue
        cc_wf(&g, "static %s %s;\n", cc_type(&g, gl.type), gl.symbol)
    }
    // globals
    for &gl in p.globals {
        switch gl.linkage {
        case .Internal:    cc_ws(&g, "static ")
        case .LinkOnceOdr: cc_ws(&g, "__attribute__((weak)) ")
        case .External:
        }
        cc_wf(&g, "%s %s", cc_type(&g, gl.type), gl.symbol)
        if init, ok := gl.init.?; ok {
            cc_ws(&g, " = ")
            cc_expr(&g, init)
        }
        cc_ws(&g, ";\n")
    }
    cc_ws(&g, "\n")

    // ASTRA-6.2 FIX: Initialize library globals on load when there is no Gala entry point,
    has_main := false
    for fn in p.fns {
        if fn.symbol == "main" && fn.body != nil do has_main = true
    }
    if !has_main {
        for fn in p.fns {
            if fn.name == "$init_globals" {
                cc_ws(&g, "__attribute__((constructor)) static void gala_library_startup(void) { ")
                cc_ws(&g, fn.symbol)
                cc_ws(&g, "(); }\n")
            }
        }
    }
    // bodies
    for _, i in p.fns do cc_fn_def(&g, IRFnId(i))

    // real C entry point around gala's main
    for fn, i in p.fns {
        if fn.symbol != "main" do continue
        if _, has := fn.body.?; !has do continue
        ft := p.types[fn.type].(IRFnType)
        // before the bodies / entry point
        cc_ws(&g, "static int gala_argc_v; static char** gala_argv_v;\n")
        cc_ws(&g, "uint32_t gala_argc(void) { return (uint32_t)gala_argc_v; }\n")
        cc_ws(&g, "void* gala_argv(uint32_t i) { return gala_argv_v[i]; }\n\n")

        // entry point
        cc_ws(&g, "int main(int argc, char** argv) {\n")
        cc_ws(&g, "    gala_argc_v = argc; gala_argv_v = argv;\n")   // must precede $init_globals
        for f in p.fns {
            if f.name == "$init_globals" do cc_wf(&g, "    %s();\n", f.symbol)
        }
        if cc_is_void(&g, ft.ret) {
            cc_ws(&g, "    gala_main();\n    return 0;\n")
        } else {
            cc_ws(&g, "    return (int)gala_main();\n")
        }
        cc_ws(&g, "}\n")
        break
    }

    data := transmute([]byte)strings.to_string(g.sb)
    // ASTRA 6.2 FIX: report failed C source writes before invoking the toolchain.
    if err := os.write_entire_file(path, data); err != nil {
        gala_panic("Failed to write generated C:", path, err)
    }
    debugln("wrote", path)
}
