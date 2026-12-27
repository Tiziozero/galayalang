package main

import "core:fmt"
import "core:slice"
import "core:strings"

// expr_types stores types named by the source, such as a cast destination.
// tc_types stores expression results. A literal can stay untyped until its use.
TcContext :: struct {
    in_function: bool,
    fn_ret_ty: Maybe(TypeId),
    // The innermost target may be a named conditional or a loop.
    in_target: Maybe(StmtId),
}
tctx := TcContext{}

// Expected types

// Use after tc_expr when the destination is known. A u8 destination
// gives both 7 and 300 the same type.
@(private="file")
apply_expected_type :: proc(id: ExprId, want: TypeId) -> (TypeId, bool, string) {
    t, ok, msg := assignable(want, expr_ty(id))
    if !ok do return 0, false, msg
    propagate_type(t, id)
    return t, true, ""
}

// Check type compatibility without changing the expression. The result is
// the type to give the value, which can differ from the destination for any.
assignable :: proc(to, target: TypeId, loc := #caller_location) -> (TypeId, bool, string) {
    if is_untyped(to) {
        gala_panicf("assignable \"to\" can't be untyped, but is. ({})\n\tcalled here: {}", tts(to), loc)
    }
    if get_type(to).kind == .Any {
        t, ok, msg := get_assignable_default_type(target)
        if !ok do return 0, false, msg
        return concrete_assignment_type(t)
    }

    if types_equal(to, target) do return concrete_assignment_type(to)
    if !is_untyped(target) {
        return 0, false, fmt.aprintf("Types {} and {} don't match.", tts(target), tts(to))
    }

    ok, reason := check_coercion(to, target)
    if !ok {
        if reason != "" do return 0, false, reason
        return 0, false, fmt.aprintf("Can't use {} as {}.", tts(target), tts(to))
    }
    return concrete_assignment_type(to)
}

@(private="file")
concrete_assignment_type :: proc(t: TypeId) -> (TypeId, bool, string) {
    if !is_concrete_type(t) {
        return 0, false, fmt.aprintf("rhs doesn't have a concrete/is generic type ({}).", tts(t))
    }
    return t, true, ""
}

// Without an expected type, only numeric literals have a default.
get_assignable_default_type :: proc(t: TypeId) -> (TypeId, bool, string) {
    if get_type(t).kind == .Void do return 0, false, "can't assign value of type void"
    if !is_untyped(t) do return t, true, ""
    #partial switch get_type(t).kind {
    case .UntypedInteger: return ty_from_name("i64"), true, ""
    case .UntypedFloat: return ty_from_name("f64"), true, ""
    case .UntypedSelector:
        return 0, false, fmt.aprintf("can't infer an enum from \".{}\" alone, write Enum.{} or give the variable a type", get_type(t).name, get_type(t).name)
    case: return 0, false, "can't determine valid type from expression (only untyped numbers are inferable)"
    }
}

can_coerce_to :: proc(to, target: TypeId) -> bool {
    ok, _ := check_coercion(to, target)
    return ok
}

// A list or selector can explain which element or name failed.
@(private="file")
check_coercion :: proc(to, target: TypeId) -> (bool, string) {
    src := get_type(target)
    dst := get_type(to)
    #partial switch src.kind {
    case .UntypedInteger:
        return is_integer(to) || is_float(to) || is_byte_like(to) || is_pointer(to), ""
    case .UntypedFloat:
        return is_float(to), ""
    case .UntypedStruct:
        if is_generic(to) do return false, ""
        if elem, holds, is_list := list_target(dst); is_list {
            msg := untyped_list_mismatch(elem, holds, src)
            return msg == "", msg
        }
        return untyped_struct_fits(dst, src), ""
    case .UntypedSelector:
        if dst.kind == .Enum {
            if _, found := enum_variant_value(to, src.name); found do return true, ""
        }
        return false, selector_mismatch(to, target)
    }

    if dst.kind == .Any && src.kind != .Any {
        _, ok, msg := assignable(to, target)
        return ok, msg
    }
    return types_equal(to, target), ""
}

selector_mismatch :: proc(to, selector: TypeId) -> string {
    name := get_type(selector).name
    if !is_enum(to) do return fmt.aprintf("Can't use \".{}\" as {}: it's not an enum.", name, tts(to))
    return fmt.aprintf("Enum {} has no variant \"{}\".", tts(to), name)
}

// The destination supplies a type. Conversion to its storage width belongs to code generation.
propagate_type :: proc(t: TypeId, id: ExprId) {
    // A literal or named constant such as NULL can take a pointer type.
    // Never evaluate an expression to decide whether it is an address.
    if is_pointer(t) {
        if own, has := try_expr_ty(id); has && get_type(own).kind == .UntypedInteger {
            _, literal := get_expr(id).(Number)
            _, symbol := get_expr(id).(Symbol)
            named_constant := symbol && get_obj(expr_obj(id)).kind == .Constant
            if !literal && !named_constant {
                compile_error(get_span(id), "Only a constant can be used as %s here. Use cast(%s) for an address worked out at run time.", tts(t), tts(t))
            }
        }
    }

    #partial switch i in get_expr(id) {
    case UnNot, BoolLitFalse, BoolLitTrue, String, Reference, Deref, TakeSlice, SliceFrom,
         Index, FixedSizeArray, SliceLit, Cast, Transmute,
         Symbol, FnCall, FnLit, FieldAccess, TypeInfoOf, GenericInst:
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
        propagate_type(t, i.expr)
    }
    case Ternary: { // an untyped `c ? 1 : 2` hands its final type to both branches
        if !is_untyped(expr_ty(id)) do return
        for side in ([2]ExprId{i.then_expr, i.else_expr}) {
            st := expr_ty(side)
            if get_type(st).kind == .UntypedSelector {
                if ok, msg := check_coercion(t, st); !ok do compile_error(get_span(side), "%s", msg)
            }
            propagate_type(t, side)
        }
    }
    case Binop: {
        if !is_untyped(expr_ty(id)) do return
        // An integer expression can acquire a float type from its destination.
        if !tc_allows_binop(t, i.kind) {
            compile_error(get_span(id), "Can't use `%s` on %s.", ct_op_text(i.kind), tts(t))
        }
        propagate_type(t, i.left)
        propagate_type(t, i.right)
    }
    // Runtime lengths take the chosen integer width, including truncation.
    case Len, TypeIdOf, SizeOf, Number: {}
    case ImplicitSelector:
        if !is_enum(t) do panic("propagate_type: selector settled on a non-enum")
    case:
        debugln(i)
        panic("unhandled node")
    }
    get_ctx().tc_types[id] = t
}

// Modules and declarations

typecheck_module :: proc(ast: ^AST, mid: ModId, resolved_path: string) {
    tctx = TcContext{false, nil, nil}

    previous_module := current_module_id
    current_module_id = mid
    defer current_module_id = previous_module
    tc_items(ast.items[:])

    tctx = TcContext{false, nil, nil}
}

tc_items :: proc(items: []ItemId) {
    ctx := get_ctx()
    // Defaults can use globals, and function bodies can call later declarations.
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
        // Check typed constants even when they are unused.
        case ConstDec: if i.type != nil {
            value := resolved_constant(item_obj(id))
            tc_expr(value)
            get_obj(item_obj(id)).type = expr_ty(value) // shown on hover
        }
        case EnumDec: {}
        case ComptimeAssert: {} // checked by the resolver
        case:
            debugln(i)
            panic("unhandled node")
        }
    }
}

tc_global_var :: proc(id: ItemId, i: GlobalVarDec) {
    span := get_span(id)
    tc_expr(i.value)
    if !is_known_at_comptime(i.value) {
        compile_error(get_span(i.value), "Expression can not be known at compile time")
    }
    tc_initializer(item_obj(id), i.value, span, local = false)
}

// Both local and global declarations arrive with a checked initializer.
tc_initializer :: proc(oid: ObjId, value: ExprId, span: Span, local: bool) {
    if declared, typed := get_obj(oid).type.(TypeId); typed {
        _, ok, msg := apply_expected_type(value, declared)
        if !ok do compile_error(span, msg)
        return
    }

    t, ok, msg := get_assignable_default_type(expr_ty(value))
    // Inferred locals need a concrete type. Globals already passed the constant check.
    if ok && local do t, ok, msg = concrete_assignment_type(t)
    get_obj(oid).type = t
    if !ok do compile_error(span, msg)
    propagate_type(t, value)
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
        if ok do propagate_type(t, d.expr)
    } else {
        t, ok, msg = apply_expected_type(d.expr, d.ty)
    }
    if !ok {
        if site != .Named do compile_error(get_span(d.obj), "Default argument error: \"{}\": {}.", d.name, msg)
        if d.inferred do compile_error(get_span(d.obj), "Can't infer the type of parameter \"{}\": {}.", d.name, msg)
        compile_error(get_span(d.obj), "Fn default param error: \"{}\": {}.", d.name, msg)
    }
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

// Statements

// An inferred declaration must have its type before the next directive runs.
// A directive can itself introduce names needed by the next statement.
tc_stmts :: proc(scope: ^Scope, stmts: []StmtId) {
    for id in stmts {
        resolve_stmt(scope, id)
        tc_stmt(scope, id)
    }
}

tc_stmt :: proc(scope: ^Scope, id: StmtId) {
    // Locate statement failures even when the diagnostic itself has no span.
    previous_entry := lsp_semantic_span
    if lsp_checking do lsp_semantic_span = get_span(id)
    defer lsp_semantic_span = previous_entry
    span := get_span(id)
    #partial switch i in get_stmt(id) {
    case VarDec:     tc_variable_decl(id, i)
    case Assignment: tc_assignment_stmt(id, i)
    case Return:     tc_return_stmt(id, i)
    case ForLoop:    tc_for_loop(scope, id, i)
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
    case ExprId:
        tc_expr(i, allow_multiple = true) // standalone calls discard all results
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
    case:
        debugln(i)
        panic("unhandled node")
    }
}

@(private="file")
tc_variable_decl :: proc(id: StmtId, i: VarDec) {
    span := get_span(id)
    if dest, has_dest := i.destination.(ExprId); has_dest {
        tc_expr(dest)
        ptr_ty := expr_ty(dest)
        target, valid := deref_type(ptr_ty)
        assert(valid)
        get_obj(stmt_obj(id)).type = target
    }
    if i.unpack_count != 0 {
        tc_expr(i.value, allow_multiple = true)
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
    // Multiple assignment saves addresses before writing through them.
    if i.assign_target do check_can_assign(get_expr(i.value).(Reference).expr)
    // A switch binding exposes the selected payload.
    if i.variant_switch && !is_tagged_union(get_type(t)) {
        compile_error(get_span(i.value), "`switch v := ...` binds a variant's payload, so it needs a tagged union (`union Name tagged {{ ... }}`), got {}.", tts(t))
    }
    tc_initializer(stmt_obj(id), i.value, span, local = true)
}

@(private="file")
tc_assignment_stmt :: proc(id: StmtId, i: Assignment) {
    reject_variant_projection(i.target, "assign to a variant")
    tc_expr(i.target)
    tc_expr(i.value)
    check_can_assign(i.target)
    if is_untyped(expr_ty(i.target)) {
        compile_error(get_span(i.target), "Can't assign to target: target is untyped")
    }
    _, ok, msg := apply_expected_type(i.value, expr_ty(i.target))
    if !ok do compile_error(get_span(id), "Assign error: {}.", msg)
}

@(private="file")
tc_return_stmt :: proc(id: StmtId, i: Return) {
    span := get_span(id)
    if !tctx.in_function do compile_error(span, "Can only return in a function.")
    rt, required := tctx.fn_ret_ty.(TypeId)
    e, has_value := i.expr.(ExprId)
    if !has_value {
        if required && !is_void(rt) do compile_error(span, "Expected a return value.")
        return
    }
    if !required do compile_error(span, "Function does not expect a return value.")

    if i.multiple {
        parts := get_expr(e).(AggregateLit).positional
        signature := get_type(rt)
        if signature.kind != .Results || len(signature.results) != len(parts) {
            compile_error(span, "Got %d return values, expected %s.", len(parts), tts(rt))
        }
        results := signature.results
        for part, index in parts {
            tc_lit_value(part.expr, results[index], part.span, "Return")
        }
        set_expr_ty(e, rt)
        return
    }
    if get_type(rt).kind == .Results {
        // Direct forwarding preserves all results without creating a value.
        tc_expr(e, allow_multiple = true)
        if !types_equal(rt, expr_ty(e)) {
            compile_error(get_span(e), "Expected return values %s, got %s.", tts(rt), tts(expr_ty(e)))
        }
        return
    }

    tc_expr(e)
    _, ok, _ := apply_expected_type(e, rt)
    if !ok {
        compile_error(get_span(e), "Can't assign type {} to function return type {}.", tts(expr_ty(e)), tts(rt))
    }
}

@(private="file")
tc_for_loop :: proc(scope: ^Scope, id: StmtId, i: ForLoop) {
    span := get_span(id)
    loop_scope := new_scope(scope)
    for &n in i.names {
        n.oid = new_object(&loop_scope, {kind = .LoopVariable, read_only = .LoopVar, name = n.name}, n.span)
    }
    tc_expr(i.expr)
    t := expr_ty(i.expr)
    // Integer loops use the bound's type. Collection loops can also bind an index.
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

tc_condition :: proc(id: ExprId) {
    tc_expr(id)
    if !is_bool(expr_ty(id)) do compile_error(expr_span(id), "Condition must have boolean types.")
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
    return loop_has_jump(loop, include_continue = true)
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

// Assignment targets

// Check projections before checking the field as a read so the error
// explains why the destination cannot be written.
reject_variant_projection :: proc(target: ExprId, action: string) {
    fa, is_access := get_expr(target).(FieldAccess)
    if !is_access || fa.variant_read != .Assert do return
    tc_expr(fa.target)
    if is_tagged_union(get_type(expr_ty(fa.target))) {
        compile_error(get_span(target), "Can't %s: tagged union projections are read-only; assign the whole union.", action)
    }
}

// String bytes have addresses but cannot be assigned to.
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
    // Array elements inherit the array's addressability. Slices and strings point to storage.
    case Index:
        if get_type(expr_ty(e.target)).kind == .FixedSizeArray do return expr_has_address(e.target)
        return true, ""
    case FieldAccess:
        if is_tagged_union(get_type(expr_ty(e.target))) {
            return false, "tagged union projections are read-only; assign the whole union"
        }
        return expr_has_address(e.target)
    case Deref: return true, ""
    case: return false, "it's a temporary value, not a variable"
    }
}

// Expressions

// Only the outer call can supply multiple results.
tc_expr :: proc(id: ExprId, allow_multiple := false, loc := #caller_location) {
    ctx := get_ctx()
    span := get_span(id)
    #partial switch i in get_expr(id) {
    case Binop:        tc_binary_expr(id, i)
    case FieldAccess:  tc_field_access(id, i)
    case AggregateLit: tc_aggregate_lit(id)
    case Cast:         tc_cast_expr(id, i)
    case Transmute:    tc_transmute_expr(id, i)
    case Index:        tc_index_access(id, i)
    case SliceFrom:    tc_slice_from(id, i)
    case TakeSlice:    tc_take_slice(id, i)
    case GenericInst:  tc_standalone_inst(id)

    case Number: {
        if is_float_literal(i.text) {
            ctx.tc_types[id] = intern_type(Type{kind = .UntypedFloat})
        } else {
            ctx.tc_types[id] = intern_type(Type{kind = .UntypedInteger})
        }
    }
    case Len: {
        tc_expr(i.target)
        t := expr_ty(i.target)
        k := get_type(t).kind
        if k != .Slice && k != .String && k != .FixedSizeArray {
            compile_error(get_span_expr(id), "Can't take len of an expression of type %s.", tts(t))
        }
        ctx.tc_types[id] = intern_type({kind = .UntypedInteger})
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
        ctx.tc_types[id] = intern_type(Type{kind = .UntypedInteger})
    }
    case SizeOf:
        tc_query_operand(id, i.t, i.expr, i.names_type, "take the @size_of")
        ctx.tc_types[id] = intern_type(Type{kind = .UntypedInteger})
    case TypeInfoOf: {
        tc_expr(i.expr)

        t := expr_ty(i.expr)
        _, ok, err := apply_expected_type(i.expr, ty_from_name("i64"))
        if !ok {
            compile_error(get_span_expr(id), "`type_info` takes an i64 type id, got %s (%s).", tts(t), err)
        }
        ctx.tc_types[id] = expr_res_ty(id)
    }
    case BoolLitFalse, BoolLitTrue: ctx.tc_types[id] = bool_ty()
    case String: ctx.tc_types[id] = ty_from_name("string")
    case Symbol: {
        if _, names_type := ctx.expr_types[id]; names_type {
            compile_error(span, "\"{}\" is a type, not a value.", i.name)
        }
        oid := expr_obj(id)
        o := get_obj(oid)
        if o.type == nil {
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
        tc_expr(i.expr)
        t := expr_ty(i.expr)
        if !can_reference(t) {
            compile_error(span, "can't take reference of expr off type type {}.", tts(t))
        }
        if ok, r := expr_has_address(i.expr); !ok {
            compile_error(span, "can't take reference of expr: {}.", r)
        }
        ctx.tc_types[id] = intern_type({kind = .Pointer, ptr = t})
    }
    case Deref: {
        tc_expr(i.expr)
        t := expr_ty(i.expr)
        if !can_dereference(t) {
            compile_error(span, "can't dereference of expr off type type {}.", tts(t))
        }
        assert(get_type(t).kind == .Pointer)
        ctx.tc_types[id] = get_type(t).ptr
    }
    case FixedSizeArray: {
        if len(i.initialiser) > i.size {
            compile_error(span, "Too many elements in array initialiser: expected at most %d, got %d.", i.size, len(i.initialiser))
        }
        elem := tc_collection_elements(id, i.initialiser, "Array")
        ctx.tc_types[id] = intern_type({kind = .FixedSizeArray, fixed_size_array = {type = elem, size = i.size}})
    }
    case SliceLit: {
        elem := tc_collection_elements(id, i.initialiser, "Slice")
        ctx.tc_types[id] = intern_type({kind = .Slice, slice = {type = elem}})
    }
    case UnNegative: {
        tc_expr(i.expr)
        t := expr_ty(i.expr)
        if is_pointer(t) || (!is_numeric(t) && get_type(t).kind != .Byte) {
            compile_error(get_span_expr(id), "Can't negate an expression of type %s.", tts(t))
        }
        get_ctx().tc_types[id] = t
    }
    case UnNot: {
        tc_expr(i.expr)
        t := expr_ty(i.expr)
        if !is_bool(t) && !tc_integer_operand(t) {
            compile_error(get_span_expr(id), "`!` needs a bool or integer, got %s.", tts(t))
        }
        if is_numeric_untyped(t) do apply_default_type(i.expr)
        get_ctx().tc_types[id] = bool_ty()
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
        tyid, has := ctx.expr_types[id]
        assert(has)
        tc_defaults(tyid, .Literal)
        fs, has_scope := ctx.literal_scopes[id]
        assert(has_scope)
        tc_function_body(&fs, tyid, i.block.stmts, span, "", .Literal)
        ctx.tc_types[id] = tyid
    }
    case ImplicitSelector: {
        t := Type{kind = .UntypedSelector, name = i.field}
        append(&ctx.types, t)
        ctx.tc_types[id] = TypeId(len(ctx.types) - 1)
    }
    case:
        debugln(i)
        panic("unhandled node")
    }
}

// The target of Color.RED names a type. Unpacking and variant reads use
// the same syntax as ordinary field access but have different results.
@(private="file")
tc_field_access :: proc(id: ExprId, i: FieldAccess) {
    ctx := get_ctx()
    span := get_span(id)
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
        tc_variant_read(id, i, tid)
        return
    }
    // Only a tagged union read can supply the extra boolean.
    if i.variant_read == .With_Ok {
        compile_error(span, "`a, ok := x.{}` needs x to be a tagged union (`union Name tagged {{ ... }}`), got {}.", i.field, tts(tid))
    }
    fields, ok := struct_fields(tid)
    if !ok {
        compile_error(span, "Can't access field \"{}\" of type {}.", i.field, tts(tid))
    }
    index, found := find_field(fields, i.field)
    if !found {
        compile_error(span, "Can't find field \"{}\" in type {}.", i.field, tts(tid))
    }
    ctx.tc_types[id] = fields[index].type
}

// A single-value read would require a runtime tag check.
ALLOW_UNCHECKED_VARIANT_READS :: false

@(private="file")
tc_variant_read :: proc(id: ExprId, i: FieldAccess, tid: TypeId) {
    span := get_span(id)
    payload := tagged_union_payload_type(get_type(tid))
    variants := get_type(payload).union_fields
    index, exists := find_field(variants, i.field)
    if !exists {
        compile_error(span, "Tagged union {} has no variant {}.", tts(tid), i.field)
    }
    if i.variant_read == .Assert && !ALLOW_UNCHECKED_VARIANT_READS {
        compile_error(span, "Reading a tagged union variant without `ok` isn't enabled yet. Use `value, ok := u.name`, or `switch v := u`.")
    }

    value_type := variants[index].type
    if i.variant_read != .With_Ok {
        get_ctx().tc_types[id] = value_type
        return
    }
    parts := make([]TypeId, 2)
    parts[0], parts[1] = value_type, bool_ty()
    get_ctx().tc_types[id] = intern_type({kind = .Results, results = parts})
}

// Explicit conversions

@(private="file")
apply_default_type :: proc(id: ExprId) {
    t, ok, msg := get_assignable_default_type(expr_ty(id))
    if !ok {
        compile_error(get_span(id), "Default type error (since target is untyped): {}.", msg)
    }
    propagate_type(t, id)
}

@(private="file")
tc_transmute_expr :: proc(id: ExprId, i: Transmute) {
    to := expr_res_ty(id)
    tc_expr(i.target)
    apply_default_type(i.target)
    // Explicit transmute checks value types only, without comparing storage sizes.
    if !is_concrete_type(expr_ty(i.target)) || !is_concrete_type(to) || is_void(to) {
        compile_error(get_span(id), "Can't transmute expression of type {} to {}.", tts(expr_ty(i.target)), tts(to))
    }
    get_ctx().tc_types[id] = to
}

@(private="file")
tc_cast_expr :: proc(id: ExprId, i: Cast) {
    to := expr_res_ty(id)
    tc_expr(i.target)
    if i.coerce {
        // A typed constant uses assignment rules even though it has a Cast node.
        _, fits, msg := apply_expected_type(i.target, to)
        if !fits do compile_error(get_span(i.target), "Constant of type %s: %s", tts(to), msg)
        get_ctx().tc_types[id] = to
        return
    }

    // Give an untyped integer the requested type directly.
    if get_type(expr_ty(i.target)).kind == .UntypedInteger && (is_integer(to) || is_byte_like(to)) {
        propagate_type(to, i.target)
    } else {
        apply_default_type(i.target)
    }
    if !can_cast_to(expr_ty(i.target), to) {
        compile_error(get_span(id), "Can't cast from type {} to {}.", tts(expr_ty(i.target)), tts(to))
    }
    get_ctx().tc_types[id] = to
}

// Indexing and slicing

@(private="file")
tc_index_access :: proc(id: ExprId, i: Index) {
    tc_expr(i.target)
    tc_expr(i.index)
    target_ty := expr_ty(i.target)
    index_ty, ok, msg := get_assignable_default_type(expr_ty(i.index))
    if !ok {
        compile_error(get_span(i.index), "Index error: %s.", msg)
    }
    propagate_type(index_ty, i.index)
    if !can_be_indexed(target_ty) {
        compile_error(get_span(i.target), "expression of type {} can't be indexed.", tts(target_ty))
    }
    if !is_valid_index_type(index_ty) {
        compile_error(get_span(i.index), "expression of type {} can't be used as an index.", tts(index_ty))
    }
    t := get_indexable_type(target_ty)
    get_ctx().tc_types[id] = t
}

@(private="file")
tc_slice_from :: proc(id: ExprId, i: SliceFrom) {
    tc_expr(i.pointer)
    elem, typed_pointer := deref_type(expr_ty(i.pointer))
    if !typed_pointer {
        compile_error(get_span(i.pointer), "@slice needs a typed pointer (^T) as its first argument.")
    }
    tc_expr(i.count)
    count_ty := ty_from_name("u64")
    if _, ok, _ := apply_expected_type(i.count, count_ty); !ok {
        compile_error(get_span(i.count), "@slice needs a u64 element count.")
    }
    get_ctx().tc_types[id] = intern_type({kind = .Slice, slice = {type = elem}})
}

@(private="file")
tc_take_slice :: proc(id: ExprId, i: TakeSlice) {
    tc_expr(i.target)
    target_ty := expr_ty(i.target)

    if !is_array_type(target_ty) {
        compile_error(get_span(i.target), "Can't slice a value of type %s.", tts(target_ty))
    }

    if !i.empty_start do tc_index_expr(i.start)
    if !i.empty_end   do tc_index_expr(i.end)
    if get_type(target_ty).kind == .String {
        get_ctx().tc_types[id] = target_ty
        return
    }
    elem := get_indexable_type(target_ty)
    get_ctx().tc_types[id] = intern_type({kind = .Slice, slice = {type = elem}})
}

get_indexable_type :: proc(id: TypeId) -> TypeId {
    t := get_type(id)
    #partial switch t.kind {
    case .Slice: return t.slice.type
    case .FixedSizeArray: return t.fixed_size_array.type
    case .String: return ty_from_name("byte")
    case: panic("expected an indexable type")
    }
}

// Slice bounds default to i64 when no type is given.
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

// The destination supplies the enum for a pair of bare selectors.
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
        r, ok, msg := apply_expected_type(literal, typed)
        if !ok {
            compile_error(get_span(id), "The branches of `? :` don't match: %s", msg)
        }
        return r
    }
    if ua && ub {
        if is_numeric_untyped(ta) && is_numeric_untyped(tb) {
            return intern_type({kind = .UntypedFloat}) // one int, one float literal
        }
        if get_type(ta).kind == .UntypedSelector && get_type(tb).kind == .UntypedSelector {
            return ta // both checked against the real enum in propagate_type
        }
    }
    compile_error(get_span(id), "The branches of `? :` have different types: %s and %s.", tts(ta), tts(tb))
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

// Binary expressions

bool_ty :: proc() -> TypeId { return ty_from_name("bool") }

@(private="file")
tc_integer_operand :: proc(t: TypeId) -> bool {
    #partial switch get_type(t).kind {
    case .Int_8, .Int16, .Int32, .Int64,
         .UInt_8, .UInt16, .UInt32, .UInt64,
         .Byte, .UntypedInteger:
        return true
    }
    return false
}

@(private="file")
tc_allows_binop :: proc(t: TypeId, kind: BinopKind) -> bool {
    if tc_integer_operand(t) do return true
    if is_pointer(t) do return kind == .Equal || kind == .NotEqual
    if is_float(t) || get_type(t).kind == .UntypedFloat {
        #partial switch kind {
        case .Addition, .Subtraction, .Multiply, .Divide,
             .Equal, .NotEqual, .Less, .LessEqual, .Greater, .GreaterEqual:
            return true
        }
        return false
    }
    return can_binop(t, kind)
}

// Comparisons and logical operators return bool. Their operands keep a common type.
binop_res_ty :: proc(kind: BinopKind, r: TypeId) -> (TypeId, TypeId, bool, string) {
    switch kind {
    case .Addition, .Subtraction, .Multiply, .Divide,
         .Modulo, .BitAnd, .BitOr, .BitXor, .ShiftLeft, .ShiftRight:
        return r, r, true, ""
    case .Equal, .NotEqual, .Less, .LessEqual, .Greater, .GreaterEqual,
         .LogicalAnd, .LogicalOr:
        if is_numeric_untyped(r) {
            v, ok, _ := get_assignable_default_type(r)
            assert(ok)
            return bool_ty(), v, true, ""
        }
        return bool_ty(), r, true, ""
    }
    panic("unknown binary operator")
}

@(private="file")
binary_operand_type :: proc(kind: BinopKind, e1, e2: ExprId) -> (TypeId, bool, string) {
    left := expr_ty(e1)
    right := expr_ty(e2)
    // Check both operands before the equal-type shortcut or numeric inference.
    if is_pointer(left) || is_pointer(right) {
        ptr := left if is_pointer(left) else right
        if kind != .Equal && kind != .NotEqual {
            return 0, false, fmt.aprintf("Can't use `%s` on %s.", ct_op_text(kind), tts(ptr))
        }
        other := right if is_pointer(left) else left
        if types_equal(ptr, other) || get_type(other).kind == .UntypedInteger {
            return ptr, true, ""
        }
        return 0, false, fmt.aprintf("{} and {} are different types.", tts(left), tts(right))
    }

    if types_equal(left, right) do return left, true, ""

    if is_enum(left) && get_type(right).kind == .UntypedSelector do return left, true, ""
    if is_enum(right) && get_type(left).kind == .UntypedSelector do return right, true, ""

    left_numeric := is_numeric(left) || get_type(left).kind == .Byte
    right_numeric := is_numeric(right) || get_type(right).kind == .Byte
    if !is_untyped(left) && !is_untyped(right) && !(left_numeric && right_numeric) {
        return 0, false, fmt.aprintf("{} and {} are different types.", tts(left), tts(right))
    }
    if !left_numeric {
        compile_error(get_span(e1), "Expression is not numeric (got {})", tts(left))
    }
    if !right_numeric {
        compile_error(get_span(e2), "Expression is not numeric (got {})", tts(right))
    }

    if !is_untyped(left) && !is_untyped(right) {
        return 0, false, fmt.aprintf("Can't use `%s` on %s and %s; convert one with cast.", ct_op_text(kind), tts(left), tts(right))
    }
    if !is_untyped(left) {
        if (is_integer(left) || get_type(left).kind == .Byte) && get_type(right).kind == .UntypedFloat {
            return 0, false, fmt.aprintf("Can't use `%s` on %s and a float literal.", ct_op_text(kind), tts(left))
        }
        return left, true, ""
    }
    if !is_untyped(right) {
        if (is_integer(right) || get_type(right).kind == .Byte) && get_type(left).kind == .UntypedFloat {
            return 0, false, fmt.aprintf("Can't use `%s` on a float literal and %s.", ct_op_text(kind), tts(right))
        }
        return right, true, ""
    }

    if get_type(left).kind == .UntypedFloat || get_type(right).kind == .UntypedFloat {
        return intern_type({kind = .UntypedFloat}), true, ""
    }
    return intern_type({kind = .UntypedInteger}), true, ""
}

binop :: proc(kind: BinopKind, e1, e2: ExprId, loc := #caller_location) -> (TypeId, bool, string) {
    common, ok, msg := binary_operand_type(kind, e1, e2)
    if !ok do return 0, false, msg
    if !tc_allows_binop(common, kind) {
        return 0, false, fmt.aprintf("Can't use `%s` on %s.", ct_op_text(kind), tts(common))
    }
    if is_enum(common) {
        for side in ([2]ExprId{e1, e2}) {
            t := expr_ty(side)
            if get_type(t).kind != .UntypedSelector do continue
            if fits, reason := check_coercion(common, t); !fits do return 0, false, reason
        }
    }

    result, operand, valid, reason := binop_res_ty(kind, common)
    if !valid do return 0, false, reason
    propagate_type(operand, e1)
    propagate_type(operand, e2)
    return result, true, ""
}

// In u == .variant only the selector takes the tag type.
@(private="file")
tc_variant_test :: proc(id: ExprId, kind: BinopKind, value, sel: ExprId) -> bool {
    selector := get_type(expr_ty(sel))
    if selector.kind != .UntypedSelector do return false
    union_ty := get_type(expr_ty(value))
    if union_ty.kind == .Union {
        compile_error(get_span(id), "`== .{}` needs a tagged union (`union Name tagged {{ ... }}`); a C union doesn't know which field it holds.", selector.name)
    }
    if !is_tagged_union(union_ty) do return false
    if kind != .Equal && kind != .NotEqual {
        compile_error(get_span(id), "A variant test requires == or !=.")
    }
    tag := tagged_union_tag_type(union_ty)
    if !can_coerce_to(tag, expr_ty(sel)) {
        compile_error(get_span(sel), "Unknown variant {} for {}.", selector.name, union_ty.name)
    }
    propagate_type(tag, sel)
    return true
}

@(private="file")
tc_binary_expr :: proc(id: ExprId, i: Binop) {
    tc_expr(i.left)
    tc_expr(i.right)
    if tc_variant_test(id, i.kind, i.left, i.right) || tc_variant_test(id, i.kind, i.right, i.left) {
        get_ctx().tc_types[id] = bool_ty()
        return
    }

    result, ok, msg := binop(i.kind, i.left, i.right)
    if !ok do compile_error(get_span(id), msg)
    get_ctx().tc_types[id] = result
}

// Aggregate and collection literals

// A tagged union is stored as a tag followed by a union of payloads.
@(private="file")
tagged_union_tag_type :: proc(t: ^Type) -> TypeId {
    return t.structure.fields[0].type
}

@(private="file")
tagged_union_payload_type :: proc(t: ^Type) -> TypeId {
    return t.structure.fields[1].type
}

// A slice has no fixed capacity here. Missing array elements are zeroed.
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

// The resolver rejects mixed named and positional fields and duplicate names.
@(private="file")
literal_field_index :: proc(fields: []Field, name: string, position: int) -> (int, bool) {
    if name != "" do return find_field(fields, name)
    return position, position < len(fields)
}

untyped_struct_fits :: proc(dst, src: ^Type) -> bool {
    given := src.structure.fields
    if is_tagged_union(dst) do return untyped_struct_fits(get_type(tagged_union_payload_type(dst)), src)

    #partial switch dst.kind {
    case .Struct:
        if len(given) != len(dst.structure.fields) do return false
    case .Union:
        if len(given) != 1 || given[0].name == "" do return false
    case:
        return false
    }

    fields := aggregate_fields(dst)
    for g, i in given {
        index, found := literal_field_index(fields, g.name, i)
        if !found || !can_coerce_to(fields[index].type, g.type) do return false
    }
    return true
}

// A bare literal records the fields' initial types until its destination is known.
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

// The shape has already been checked by assignable.
propagate_aggregate :: proc(lit: AggregateLit, t: TypeId) {
    ty := get_type(t)
    if is_tagged_union(ty) {
        propagate_aggregate(lit, tagged_union_payload_type(ty))
        return
    }
    if elem, _, is_list := list_target(ty); is_list {
        for value in lit.positional do coerce_lit_value(value.expr, elem)
        return
    }

    fields := aggregate_fields(ty)
    for name, field in lit.fields {
        index, found := find_field(fields, name)
        assert(found)
        coerce_lit_value(field.expr, fields[index].type)
    }
    for value, i in lit.positional do coerce_lit_value(value.expr, fields[i].type)
}

coerce_lit_value :: proc(e: ExprId, want: TypeId) {
    _, ok, msg := apply_expected_type(e, want)
    if !ok do gala_panicf("compiler bug: literal value no longer fits: {}", msg)
}

// The fields of any follow the runtime layout.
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

// Explicit literals check each value as it is encountered.
tc_lit_value :: proc(e: ExprId, want: TypeId, span: Span, what: string) {
    tc_expr(e)
    _, ok, msg := apply_expected_type(e, want)
    if !ok {
        compile_error(span, "{} error: {}.", what, msg)
    }
}

@(private="file")
tc_named_fields :: proc(lit: AggregateLit, t: TypeId, what: string) {
    fields := aggregate_fields(get_type(t))
    for name, field in lit.fields {
        index, found := find_field(fields, name)
        if !found {
            compile_error(field.span, "{} \"{}\" has no field \"{}\".", what, tts(t), name)
        }
        tc_lit_value(field.expr, fields[index].type, field.span, what)
    }
}

tc_struct_lit :: proc(lit: AggregateLit, t: TypeId, span: Span) {
    fields := get_type(t).structure.fields

    if len(lit.fields) != 0 {
        tc_named_fields(lit, t, "Struct")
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
    if len(lit.fields) != 1 || len(lit.positional) != 0 {
        compile_error(span, "A union literal must set exactly one field by name.")
    }
    tc_named_fields(lit, t, "Union")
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
            tc_union_lit(lit, tagged_union_payload_type(get_type(t)), span)
        } else {
            tc_struct_lit(lit, t, span)
        }
    case .Union:  tc_union_lit(lit, t, span)
    case:
        compile_error(span, "Aggregate literal type can't be {}.", tts(t))
    }
    ctx.tc_types[id] = t
}

tc_collection_elements :: proc(id: ExprId, elements: []ExprId, what: string) -> TypeId {
    elem := expr_res_ty(id)
    for el in elements {
        tc_expr(el)
        _, ok, msg := apply_expected_type(el, elem)
        if !ok {
            compile_error(get_span(el), "%s element type mismatch: %s (expected %s, got %s).",
                what, msg, tts(elem), tts(expr_ty(el)))
        }
    }
    return elem
}

// Function calls

tc_fn_call :: proc(id: ExprId) {
    f := get(id).(FnCall)

    // A call can infer missing type arguments from its inputs.
    if _, is_inst := get_expr(f.target).(GenericInst); is_inst {
        template_ty, explicit := tc_generic_inst_head(f.target)
        tc_generic_fn_call(id, f, template_ty, explicit)
        return
    }

    tc_expr(f.target)
    tid := expr_ty(f.target)
    if _, has := get_ctx().tc_types[f.target]; !has {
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

    tc_defaults(tid, .Named, inferred_only = true)
    m := tc_call_inputs(id, f, fn)
    tc_call_args(f, fn, m)
    get_ctx().tc_types[id] = fn.ret_ty
}

// A standalone f::<T> has no value arguments to infer missing types from.
@(private="file")
tc_standalone_inst :: proc(id: ExprId) {
    span := get_span(id)
    ctx := get_ctx()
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

    // Record the same instance on the call and its explicitly typed target.
    if _, is_inst := get_expr(f.target).(GenericInst); is_inst {
        ctx.call_instances[f.target] = inst
        ctx.tc_types[f.target] = new_ty
    }

    inst_fn := get_type(new_ty).fn
    tc_call_args(f, inst_fn, m)
    ctx.tc_types[id] = inst_fn.ret_ty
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

tc_arg_against :: proc(f: FnCall, call_idx: int, want: TypeId) {
    a := f.args[call_idx]
    _, ok, msg := apply_expected_type(a.expr, want)
    if !ok {
        compile_error(expr_span(a.expr), "Argument {}: {}", call_idx + 1, msg)
    }
}

// Each entry indexes FnCall.args. A missing default argument uses -1.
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

// Generic functions
// Infer bindings first. Equal bindings share one concrete signature and body.
bindings_equal :: proc(a, b: map[TypeId]TypeId) -> bool {
    if len(a) != len(b) do return false
    for k, v in a {
        // Equal function signatures can have different type IDs.
        if bv, ok := b[k]; !ok || !types_equal(bv, v) do return false
    }
    return true
}

// Returns the instance key into fn_templates[template].instances.
// With explicit_only, every type parameter must come from ty_args.
instantiate_generic_fn :: proc(template: TypeId, ty_args, args: []TypeId, explicit_only: bool, span: Span) -> int {
    c := get_ctx()
    if _, ok := c.fn_templates[template]; !ok {
        panic("template doesn't exist")
    }

    bindings: map[TypeId]TypeId
    ok, msg := solve_generic_bindings(template, ty_args, args, explicit_only, &bindings)
    if !ok {
        compile_error(span, "Generic bindings error: {}.", msg)
    }

    // A call in an earlier default can reach a later signature before tc_items.
    tc_defaults(template, .Named, inferred_only = true)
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

    // Building a signature can grow the tables, so look up the template again.
    temp := &c.fn_templates[template]
    append(&temp.instances, FnInstance{ty_args, args, inst_ty, bindings, 0, false})
    key := len(temp.instances) - 1
    if c.generic_depth >= 128 {
        compile_error(span, "Generic function instantiation depth exceeds 128.")
    }
    append(&c.pending_functions, {template, key, c.generic_depth + 1})
    return key
}

// Explicit arguments bind a prefix. Remaining parameters are inferred from
// fixed and variadic arguments before untyped bindings receive defaults.
solve_generic_bindings :: proc(template: TypeId, ty_args, args: []TypeId, explicit_only: bool, bindings: ^map[TypeId]TypeId) -> (bool, string) {
    fn := get_type(template).fn
    for arg, index in ty_args do bindings^[fn.type_args[index].ty] = arg
    if !explicit_only {
        for param, i in fn.args {
            ok, msg := unify(param.ty, args[i], bindings)
            if !ok do return false, fmt.aprintf("{} in arg {}", msg, i)
        }
        if fn.is_variadic {
            for arg, i in args[len(fn.args):] {
                ok, msg := unify(fn.variadic_ty, arg, bindings)
                if !ok do return false, fmt.aprintf("{} in arg {}", msg, len(fn.args) + i)
            }
        }
    }
    for gid in get_ctx().fn_templates[template].all_params {
        if gid not_in bindings^ {
            return false, fmt.aprintf(
                "Can't infer type argument \"{}\"; supply a matching argument or declare it as an explicit type parameter",
                get_type(gid).name)
        }
    }
    for param, bound in bindings^ {
        t, ok, msg := get_assignable_default_type(bound)
        if !ok do return false, msg
        bindings^[param] = t
    }
    return true, ""
}

// Unification records bindings only. Substitution builds types once the
// complete set of arguments has been matched.
unify :: proc(template_type_id, arg_type_id: TypeId, bindings: ^map[TypeId]TypeId) -> (bool, string) {
    // A recursive call can grow the type table.
    pattern := get_type(template_type_id)^
    actual := get_type(arg_type_id)^

    #partial switch pattern.kind {
    case .Generic:
        return bind_type_parameter(template_type_id, arg_type_id, bindings)
    case .FixedSizeArray:
        if actual.kind != .FixedSizeArray || pattern.fixed_size_array.size != actual.fixed_size_array.size {
            return false, "Fixed-array size or kind mismatch"
        }
        return unify(pattern.fixed_size_array.type, actual.fixed_size_array.type, bindings)
    case .Slice:
        if actual.kind != .Slice {
            return false, fmt.aprintf("Types mismatch: expected slice, got {}", tts(arg_type_id))
        }
        if !is_generic(pattern.slice.type) {
            _, ok, msg := assignable(template_type_id, arg_type_id)
            return ok, msg
        }
        want, got := pattern.slice.type, actual.slice.type
        ok, msg := unify(want, got, bindings)
        if !ok do return false, fmt.aprintf("Slice element type mismatch: {} vs {}: {}", tts(want), tts(got), msg)
        return true, ""

    case .Pointer:
        if actual.kind != .Pointer {
            return false, fmt.aprintf("Types mismatch: expected pointer to {}, got {}", tts(pattern.ptr), tts(arg_type_id))
        }
        return unify(pattern.ptr, actual.ptr, bindings)
    case .Results:
        if actual.kind != .Results || len(pattern.results) != len(actual.results) {
            return false, "Function result count mismatch"
        }
        for part, i in pattern.results {
            if ok, msg := unify(part, actual.results[i], bindings); !ok do return false, msg
        }
        return true, ""

    case .Struct, .Union, .Function:
        if !is_generic(template_type_id) {
            _, ok, msg := assignable(template_type_id, arg_type_id)
            if ok do return true, ""
            kind := "Struct"
            if pattern.kind == .Union do kind = "Union"
            if pattern.kind == .Function do kind = "Function"
            return false, fmt.aprintf("{} type mismatch: expected {}, got {}: {}", kind, tts(template_type_id), tts(arg_type_id), msg)
        }
        if pattern.kind == .Function {
            if actual.kind != .Function {
                return false, fmt.aprintf("Types mismatch: expected function, got {}", tts(arg_type_id))
            }
            return unify_callback(pattern.fn, actual.fn, bindings)
        }
        if pattern.kind == .Union {
            if actual.kind != .Union {
                return false, fmt.aprintf("Types mismatch: expected union, got {}", tts(arg_type_id))
            }
            if pattern.name == "" do return unify_union_fields(pattern.union_fields, actual.union_fields, bindings)
        } else if actual.kind == .UntypedStruct {
            return unify_struct_literal(template_type_id, pattern.structure.fields, actual.structure.fields, bindings)
        }
        return unify_named_aggregate(template_type_id, arg_type_id, bindings)
    }

    _, ok, msg := assignable(template_type_id, arg_type_id)
    if !ok {
        return false, fmt.aprintf("Types mismatch: expected {} ({}), got {} ({}): {}",
            tts(template_type_id), pattern.kind, tts(arg_type_id), actual.kind, msg)
    }
    return true, ""
}

// A concrete argument takes priority over earlier literals. Two untyped
// numbers stay untyped until all arguments have been visited.
@(private="file")
bind_type_parameter :: proc(param, arg: TypeId, bindings: ^map[TypeId]TypeId) -> (bool, string) {
    bound, found := bindings^[param]
    if !found {
        bindings^[param] = arg
        return true, ""
    }
    if is_untyped(bound) {
        if !is_untyped(arg) {
            bindings^[param] = arg
        } else if get_type(bound).kind == .UntypedFloat || get_type(arg).kind == .UntypedFloat {
            bindings^[param] = intern_type({kind = .UntypedFloat})
        }
        return true, ""
    }
    _, ok, msg := assignable(bound, arg)
    if !ok {
        return false, fmt.aprintf("Generic type {} was previously bound to {}, but received {}: {}",
            tts(param), tts(bound), tts(arg), msg)
    }
    return true, ""
}

unify_named_aggregate :: proc(template_type_id, arg_type_id: TypeId, bindings: ^map[TypeId]TypeId) -> (bool, string) {
    tp, targs, tok := aggregate_origin(template_type_id)
    ap, aargs, aok := aggregate_origin(arg_type_id)

    if !tok || !aok || tp != ap || len(targs) != len(aargs) {
        return false, fmt.aprintf(
            "Aggregate type mismatch: expected {}, got {}",
            tts(template_type_id), tts(arg_type_id),
        )
    }

    for ta, i in targs {
        ok, msg := unify(ta, aargs[i], bindings)
        if !ok {
            return false, fmt.aprintf(
                "Aggregate generic argument {} mismatch: expected {}, got {}: {}",
                i, tts(ta), tts(aargs[i]), msg,
            )
        }
    }

    return true, ""
}

@(private="file")
unify_struct_literal :: proc(template: TypeId, want, given: []Field, bindings: ^map[TypeId]TypeId) -> (bool, string) {
    if len(given) != len(want) {
        return false, fmt.aprintf("Struct literal has {} fields, but {} has {}", len(given), tts(template), len(want))
    }

    for field, i in given {
        index, found := literal_field_index(want, field.name, i)
        if !found {
            return false, fmt.aprintf("Struct {} has no field \"{}\"", tts(template), field.name)
        }
        expected := want[index].type
        ok, msg := unify(expected, field.type, bindings)
        if !ok {
            return false, fmt.aprintf("Struct literal field {} mismatch: expected {}, got {}: {}",
                i, tts(expected), tts(field.type), msg)
        }
    }
    return true, ""
}

@(private="file")
unify_union_fields :: proc(want, got: []Field, bindings: ^map[TypeId]TypeId) -> (bool, string) {
    if len(want) != len(got) {
        return false, fmt.aprintf("Union type mismatch: expected {} fields, got {}", len(want), len(got))
    }
    for f, i in want {
        if f.name != got[i].name {
            return false, fmt.aprintf("Union field {} mismatch: expected \"{}\", got \"{}\"", i, f.name, got[i].name)
        }
        ok, msg := unify(f.type, got[i].type, bindings)
        if !ok do return false, fmt.aprintf("Union field \"{}\": {}", f.name, msg)
    }
    return true, ""
}

@(private="file")
unify_callback :: proc(want, got: FunctionType, bindings: ^map[TypeId]TypeId) -> (bool, string) {
    if got.is_generic {
        return false, "Can't pass a generic function as an argument"
    }
    if len(want.args) != len(got.args) {
        return false, fmt.aprintf(
            "Function type mismatch: expected {} params, got {}",
            len(want.args), len(got.args),
        )
    }
    if len(want.default_args) != len(got.default_args) {
        return false, "Function type mismatch: defaulted parameter count differs"
    }
    for d, i in want.default_args {
        ok, msg := unify(d.ty, got.default_args[i].ty, bindings)
        if !ok do return false, msg
    }
    // C and Gala pass variadic arguments differently.
    if want.is_variadic && want.is_extern != got.is_extern {
        return false, "Function type mismatch: variadic calling convention differs"
    }
    if want.is_variadic != got.is_variadic {
        return false, "Function type mismatch: variadic-ness differs"
    }

    for pa, i in want.args {
        ok, msg := unify(pa.ty, got.args[i].ty, bindings)
        if !ok {
            return false, fmt.aprintf(
                "Function param {} mismatch: expected {}, got {}: {}",
                i, tts(pa.ty), tts(got.args[i].ty), msg,
            )
        }
    }
    if want.is_variadic {
        ok, msg := unify(want.variadic_ty, got.variadic_ty, bindings)
        if !ok do return false, msg
    }
    ok, msg := unify(want.ret_ty, got.ret_ty, bindings)
    if !ok {
        return false, fmt.aprintf(
            "Function return type mismatch: expected {}, got {}: {}",
            tts(want.ret_ty), tts(got.ret_ty), msg,
        )
    }
    return true, ""
}

// Type substitution

// Recursive substitution can grow the type table. Copy the type before recursing.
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

ty_fill_from_generics :: proc(g: TypeId, bindings: map[TypeId]TypeId) -> TypeId {
    t := get_type(g)^
    switch t.kind {
    case .Generic:
        bound, ok := bindings[g]
        assert(ok)
        return bound
    case .Pointer:
        if !is_generic(t.ptr) do return g
        t.ptr = ty_fill_from_generics(t.ptr, bindings)
        return intern_type(t)
    case .Slice:
        if !is_generic(t.slice.type) do return g
        t.slice.type = ty_fill_from_generics(t.slice.type, bindings)
        return intern_type(t)
    case .FixedSizeArray:
        if !is_generic(t.fixed_size_array.type) do return g
        t.fixed_size_array.type = ty_fill_from_generics(t.fixed_size_array.type, bindings)
        return intern_type(t)
    case .Function:
        return build_generic_instance_type(g, bindings)
    case .Enum, .String,
         .UInt64, .UInt32, .UInt16, .UInt_8,
         .Int64, .Int32, .Int16, .Int_8,
         .Flt64, .Flt32,
         .Rune, .Byte, .Bool, .Any, .Void:
        return g
    case .Results:
        old := t.results
        parts := make([]TypeId, len(old))
        for part, i in old {
            parts[i] = part
            if is_generic(part) do parts[i] = ty_fill_from_generics(part, bindings)
        }
        return intern_type({kind = .Results, results = parts})
    case .Struct, .Union:
        if !is_generic(g) do return g
        // Named types specialize by declaration and arguments. Intern only
        // anonymous shapes, including the storage union of a tagged union.
        if t.name == "" {
            fields := substitute_fields(aggregate_fields(&t), bindings)
            set_aggregate_fields(&t, fields)
            return intern_type(t)
        }
        tmpl, targs, ok := aggregate_origin(g)
        if !ok do return g
        new_args := make([]TypeId, len(targs))
        for a, i in targs {
            new_args[i] = ty_fill_from_generics(a, bindings)
        }
        return instantiate_aggregate(tmpl, new_args, get_ctx().spans.ty_decs[tmpl])
    case .Invalid, .UntypedInteger, .UntypedFloat, .UntypedStruct, .UntypedSelector: panic("invalid type in generic substitution")
    }
    panic("unexpected type in generic substitution")
}

substitute_fields :: proc(fields: []Field, bindings: map[TypeId]TypeId) -> []Field {
    out := slice.clone(fields)
    for &f in out {
        if is_generic(f.type) do f.type = ty_fill_from_generics(f.type, bindings)
    }
    return out
}

// Generic structs and unions

// A template counts as an instance with its own parameters.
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
    // Other recursive arguments need the completed fields.
    if len(aggregate_fields(get_type(template))) == 0 {
        compile_error(span, "Recursive generic field must use the declaring type parameters.")
    }

    // Equal function signatures can have different TypeIds.
    for ins in tmpl.instances {
        if type_lists_equal(ins.args, args) do return ins.ty_id
    }

    bindings: map[TypeId]TypeId
    for p, i in tmpl.params {
        ok, msg := unify(p, args[i], &bindings)
        if !ok {
            compile_error(span, "Aggregate type argument {}: {}", i, msg)
        }
    }

    // Register the instance before substituting fields so recursive pointers
    // can refer to it while its fields are still incomplete.
    base := get_type(template)^
    tmpl_fields := aggregate_fields(&base)

    inst := base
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
    }
    return id
}

// Compile-time eligibility
// Globals must be built from compile-time expressions. This checks their
// structure without evaluating them or choosing a final numeric type.
is_known_at_comptime :: proc(id: ExprId) -> bool {
    return is_known_at_comptime_inner(id)
}

query_known_at_comptime :: proc(id: ExprId, spec: Maybe(TypeSpecifier), value: Maybe(ExprId), names_type: bool) -> bool {
    if t, has := get_ctx().expr_types[id]; has && is_generic(t) do return false
    if spec != nil || names_type do return true
    if e, has := value.(ExprId); has do return is_known_at_comptime(e)
    return true
}

is_known_at_comptime_inner :: proc(id: ExprId) -> bool {
    if is_generic(expr_ty(id)) do return false
    #partial switch k in get_expr(id) {
    case Symbol:
        o, ok := get_ctx().expr_objects[id]
        if !ok {
            panic("constant symbol has no resolved object")
        }
        obj := get_obj(o)
        if obj.kind != .FunctionSymbol && obj.kind != .Constant {
            compile_error(get_span(id), "Constant symbols must be global functions or constants (got {}).", obj)
        }
        return true

    case Number, String, BoolLitTrue, BoolLitFalse:
        return true

    case ImplicitSelector:
        // The enclosing initializer supplies the enum type.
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
        if size, has := k.size_expr.(ExprId); has && !is_known_at_comptime(size) do return false
        return all_known_at_comptime(k.initialiser)
    case SliceLit:
        return all_known_at_comptime(k.initialiser)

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
        if !k.empty_start && !is_known_at_comptime(k.start) do return false
        if !k.empty_end && !is_known_at_comptime(k.end) do return false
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
        return false
    }
}

@(private="file")
all_known_at_comptime :: proc(elements: []ExprId) -> bool {
    for el in elements {
        if !is_known_at_comptime(el) do return false
    }
    return true
}

// Exported symbols and the entry point

// Exported names must be unique, valid C symbols and avoid generated names.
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

// Only the main in the entry file starts the program.
is_entry_point :: proc(name: string, mid: ModId) -> bool {
    return name == "main" && get_ctx().mods[mid].path == get_ctx().entry_file
}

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

