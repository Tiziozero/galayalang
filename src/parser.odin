package main

import "core:path/filepath"
// ASTRA-6.2 Use the platform C runtime for parser-local recovery checkpoints.
import "core:c/libc"

import "core:strings"
import "core:fmt"

Parser :: struct {
    file:   string,
    tokens: []Token,
    i:      int,

    ignore_struct_lit: bool,
    // OPUS-5.5: what top-level @if / @switch / @link conditions can see while
    // the file is being read: `::` constants declared above in this file, and
    // the names brought in by imports above (ct_scope, whose parent holds the
    // built-in types).
    consts:   map[string]ExprId,
    ct_scope: Scope,
    // ASTRA-6.2 Nested statements and imports each use their own recovery target.
    recovery: ^libc.jmp_buf,
}

// ===========================================================================
// Helpers
// ===========================================================================

MIXED_FIELDS_MSG   :: "Can't mix named and positional fields in a struct literal."
GROUPED_DEFAULT_MSG :: "Default values can't be used with grouped parameters (`a, b: type`)."


// Ends a statement or item. The `;` is optional: consume it if it is there and
// return the span of the last token consumed, which is the end of whatever was
// just parsed (the `;`, or the last token before it).
end_stmt :: proc(p: ^Parser) -> Span {
    accept_symbol(p, ";")
    return prev_token_span(p)
}

cur_file :: proc() -> string {
    return current_file
}

span_of :: proc(e: ExprId) -> Span {
    return get_span(e)
}

span_between :: proc(a, b: Span) -> Span {
    return Span{file_name=a.file_name, start=a.start, end=b.end}
}

// ASTRA-6.2 Abandon only the current syntax rule and resume in its enclosing list.
fail_at :: proc(p: ^Parser, span: Span, msg: string) -> ! {
    source_error(span, msg)
    libc.longjmp(p.recovery, 1)
}

new_list :: proc($T: typeid) -> [dynamic]T {
    return make([dynamic]T)
}

set_expr_span :: proc(id: ExprId, span: Span) {
    copy := span
    if copy.file_name == "" do copy.file_name = cur_file()
    get_ctx().spans.exprs[id] = copy
}

add_expr :: proc(e: Expr, span: Span) -> ExprId {
    // ASTRA-6.2 Only actual symbol expressions are value-name dependencies.
    if lsp_recording != nil {
        if sym, ok := e.(Symbol); ok do append(&lsp_recording.uses, sym.name)
    }
    id := new_expr(e)
    set_expr_span(id, span)
    return id
}

add_stmt :: proc(s: Stmt, span: Span) -> StmtId {
    copy := span
    if copy.file_name == "" do copy.file_name = cur_file()
    // ASTRA-6.2 Include every local introduced by a declaration, including grouped declarations.
    if lsp_recording != nil {
        if dec, ok := s.(VarDec); ok do append(&lsp_recording.binds, dec.name)
    }
    id := new_stmt(s)
    get_ctx().spans.stmts[id] = copy
    return id
}

add_item :: proc(i: Item, span: Span) -> ItemId {
    copy := span
    if copy.file_name == "" do copy.file_name = cur_file()
    id := new_item(i)
    get_ctx().spans.items[id] = copy
    return id
}

// ===========================================================================
// Token access
// ===========================================================================

// n tokens ahead of the current one (0 = current)
peek_token :: proc(p: ^Parser, n: int) -> Token {
    i := p.i + n
    if i >= 0 && i < len(p.tokens) {
        return p.tokens[i]
    }
    return Token{kind=.EOF}
}

current_token :: proc(p: ^Parser) -> Token {
    return peek_token(p, 0)
}

next_token :: proc(p: ^Parser) -> Token {
    return peek_token(p, 1)
}

consume_token :: proc(p: ^Parser) -> Token {
    t := current_token(p)
    if p.i < len(p.tokens) do p.i += 1
    return t
}

// span of the most recently consumed token
prev_token_span :: proc(p: ^Parser) -> Span {
    if p.i > 0 && p.i - 1 < len(p.tokens) {
        return p.tokens[p.i - 1].span
    }
    return Span{}
}

is_symbol :: proc(t: Token, s: string) -> bool {
    return t.kind == .Symbol && t.text == s
}

is_kw :: proc(t: Token, k: Keyword) -> bool {
    return t.kind == .Keyword && t.kw == k
}

is_current_kw :: proc(p: ^Parser, k: Keyword) -> bool {
    return is_kw(current_token(p), k)
}

// Consumes the symbol if it is next.
accept_symbol :: proc(p: ^Parser, s: string) -> bool {
    if is_symbol(current_token(p), s) {
        consume_token(p)
        return true
    }
    return false
}

// ASTRA-6.2 Describe the spelling in the source, including a readable EOF.
token_description :: proc(p: ^Parser) -> string {
    t := current_token(p)
    if t.kind == .EOF do return "end of file"
    src := get_ctx().files[p.file]
    return fmt.tprintf("%q", src[t.span.start:t.span.end])
}

expect_symbol :: proc(p: ^Parser, str: string) -> Token {
    if !is_symbol(current_token(p), str) {
        fail_at(p, current_token(p).span, fmt.tprintf("Expected %q, found %s.", str, token_description(p)))
    }
    return consume_token(p)
}

expect_ident :: proc(p: ^Parser) -> Token {
    if current_token(p).kind != .Ident {
        fail_at(p, current_token(p).span, fmt.tprintf("Expected an identifier, found %s.", token_description(p)))
    }
    return consume_token(p)
}

// "=>" may be lexed as one symbol, or as "=" followed by ">"; accept both.
is_fat_arrow :: proc(p: ^Parser) -> bool {
    if is_symbol(current_token(p), "=>") do return true
    return is_symbol(current_token(p), "=") && is_symbol(next_token(p), ">")
}

consume_fat_arrow :: proc(p: ^Parser) {
    if is_symbol(current_token(p), "=>") {
        consume_token(p)
    } else {
        consume_token(p) // "="
        consume_token(p) // ">"
    }
}

// Closes one `::<` level. In `A::<B::<T>>` the lexer produces `>>` (and
// `>=` in `x: A::<T>= v`), so eat half of the token and leave the rest.
expect_close_angle :: proc(p: ^Parser) {
    c := current_token(p)
    if is_symbol(c, ">>") {
        p.tokens[p.i].text = ">"
        return
    }
    if is_symbol(c, ">=") {
        p.tokens[p.i].text = "="
        return
    }
    expect_symbol(p, ">")
}

// ===========================================================================
// Operators
// ===========================================================================

op_kind :: proc(t: Token) -> (kind: BinopKind, ok: bool) {
    if t.kind != .Symbol do return {}, false
    switch t.text {
    case "+":  return .Addition,     true
    case "-":  return .Subtraction,  true
    case "*":  return .Multiply,     true
    case "/":  return .Divide,       true
    case "%":  return .Modulo,       true
    case "==": return .Equal,        true
    case "!=": return .NotEqual,     true
    case "<=": return .LessEqual,    true
    case ">=": return .GreaterEqual, true
    case "<":  return .Less,         true
    case ">":  return .Greater,      true
    case "&&": return .LogicalAnd,   true
    case "||": return .LogicalOr,    true
    case "&":  return .BitAnd,       true
    case "~":  return .BitXor,       true
    case "|":  return .BitOr,        true
    case "<<": return .ShiftLeft,    true
    case ">>": return .ShiftRight,   true
    }
    return {}, false
}

compound_op_kind :: proc(t: Token) -> (kind: BinopKind, ok: bool) {
    if t.kind != .Symbol do return {}, false
    switch t.text {
    case "+=":  return .Addition,    true
    case "-=":  return .Subtraction, true
    case "*=":  return .Multiply,    true
    case "/=":  return .Divide,      true
    case "%=":  return .Modulo,      true
    case "&=":  return .BitAnd,      true
    case "|=":  return .BitOr,       true
    case "~=":  return .BitXor,      true
    case "<<=": return .ShiftLeft,   true
    case ">>=": return .ShiftRight,  true
    }
    return {}, false
}

// Go/Odin-style: bitwise ops bind tighter than comparisons.
op_precedence :: proc(t: Token) -> int {
    if t.kind != .Symbol do return -1
    switch t.text {
    case "||": return 1
    case "&&": return 2
    case "==", "!=", "<=", ">=", "<", ">": return 3
    case "+", "-", "|", "~": return 4
    case "*", "/", "%", "&", "<<", ">>": return 5
    }
    return -1
}

op_is_right_assoc :: proc(t: Token) -> bool {
    return false // extend for ** etc.
}

// ===========================================================================
// Expressions
// ===========================================================================

parse_expr_with_aggregate_lits :: proc(p: ^Parser, ignore: bool) -> ExprId {
    prev := p.ignore_struct_lit
    p.ignore_struct_lit = ignore
    defer p.ignore_struct_lit = prev
    return parse_expr(p)
}

// Header of an `if`/`while`/`for`: `Name {` is the block, not a struct lit.
parse_condition :: proc(p: ^Parser) -> ExprId {
    return parse_expr_with_aggregate_lits(p, true)
}

// Inside (), [] and {} a struct literal is unambiguous, even in a header.
parse_nested_expr :: proc(p: ^Parser) -> ExprId {
    return parse_expr_with_aggregate_lits(p, false)
}

// Struct and array literals are only allowed here, at the start of an
// expression (so `a == Foo{}` doesn't parse).
// OPUS-5.6: strings moved to parse_primary, so `s == "bob"` and `"abc"[0]` work.
parse_expr :: proc(p: ^Parser) -> ExprId {
    cur := current_token(p)
    // ASTRA-6.2 A fresh declaration on the next line cannot supply a missing RHS.
    prev := peek_token(p, -1)
    if cur.nl_before && cur.kind == .Ident && is_symbol(next_token(p), ":=") &&
       (is_symbol(prev, ":=") || is_symbol(prev, "=")) {
        end := prev_token_span(p)
        end.start = end.end
        fail_at(p, end, "Expected an expression before the next declaration.")
    }
    aggregate_lit_ok := !p.ignore_struct_lit

    switch {
    case aggregate_lit_ok && (
            is_symbol(cur, "{") || // type comes from context
            (cur.kind == .Ident && is_symbol(next_token(p), "{")) ||
            is_generic_lit_ahead(p)):
        return parse_aggregate_lit(p)
    case is_symbol(cur, "["):
        return parse_array_lit(p)
    case is_symbol(cur, "{"):
        fail_at(p, cur.span, "`{}` zero-initialiser isn't implemented yet.")
    // OPUS-5.6: the String case that was here is in parse_primary now
    }
    return parse_ternary_tail(p, parse_binop(p, 0)) // OPUS-5.5: was `return parse_binop(p, 0)`
}

// OPUS-5.5: `cond ? a : b`. Binds looser than every binary operator, so
// `x > 0 && y > 0 ? 1 : 2` tests the whole `&&`. Nests to the right:
// `a ? 1 : b ? 2 : 3` is `a ? 1 : (b ? 2 : 3)`. Each branch is a full
// expression, so it can itself be a ternary, a string or a struct literal.
parse_ternary_tail :: proc(p: ^Parser, cond: ExprId) -> ExprId {
    if !is_symbol(current_token(p), "?") do return cond
    consume_token(p) // "?"
    then_expr := parse_expr(p)
    if !is_symbol(current_token(p), ":") {
        fail_at(p, current_token(p).span,
            fmt.tprintf("Expected \":\" to finish `cond ? a : b`, found %s.", token_description(p)))
    }
    consume_token(p) // ":"
    else_expr := parse_expr(p)
    return add_expr(
        Ternary{cond=cond, then_expr=then_expr, else_expr=else_expr},
        span_between(span_of(cond), span_of(else_expr)),
    )
}

// `Name{x=1, y=2}`, `Name{1, 2}` (not both in one literal), `Name::<T>{..}`, `{..}`
parse_aggregate_lit :: proc(p: ^Parser) -> ExprId {
    ty:    Maybe(TypeSpecifier)
    start: int

    if is_symbol(current_token(p), "{") {
        // untyped: ty stays nil, the type checker decides
        start = current_token(p).span.start
    } else if is_generic_lit_ahead(p) {
        ty = parse_type(p) // GenericInstSpecifier
        inst := ty.(TypeSpecifier).(GenericInstSpecifier)
        start = inst.span.start
    } else {
        tok := expect_ident(p)
        ty = BaseType{ident=tok.text, span=tok.span}
        start = tok.span.start
    }
    consume_token(p) // "{"

    fields := make(map[string]FieldInit, allocator=context.allocator)
    positional := new_list(FieldInit)

    for !is_symbol(current_token(p), "}") {
        cur := current_token(p)
        if cur.kind == .Ident && is_symbol(next_token(p), "=") {
            if len(positional) > 0 do fail_at(p, cur.span, MIXED_FIELDS_MSG)
            fname := expect_ident(p)
            consume_token(p) // "="
            expr := parse_nested_expr(p)
            if fname.text in fields do fail_at(p, fname.span, "duplicate fields.")
            fields[fname.text] = {expr, fname.span}
        } else {
            if len(fields) > 0 do fail_at(p, cur.span, MIXED_FIELDS_MSG)
            expr := parse_nested_expr(p)
            append(&positional, FieldInit{expr, span_of(expr)})
        }
        if !accept_symbol(p, ",") do break
    }
    end := expect_symbol(p, "}")

    return add_expr(
        AggregateLit{ty=ty, fields=fields, positional=positional[:]},
        Span{file_name=current_file, start=start, end=end.span.end},
    )
}

// `[N]T{}` (zeroed) or `[N]T{a, b, c}` (trailing comma ok). N is a number
// or a constant expression.
// OPUS-5.5: also `[?]T{a, b, c}`, a fixed size array as long as its element
// list, and `[]T{a, b, c}` / `[]T{}`, a slice (see SliceLit).
parse_array_lit :: proc(p: ^Parser) -> ExprId {
    open_b := consume_token(p) // "["
    size: int
    size_expr: Maybe(ExprId)
    is_slice   := is_symbol(current_token(p), "]")                                        // OPUS-5.5
    infer_size := is_symbol(current_token(p), "?") && is_symbol(next_token(p), "]")       // OPUS-5.5
    if infer_size do consume_token(p) // "?"
    if !is_slice && !infer_size do size, size_expr = parse_array_size(p)
    expect_symbol(p, "]")
    t := parse_type(p)
    expect_symbol(p, "{")

    elems := new_list(ExprId)
    for !is_symbol(current_token(p), "}") {
        append(&elems, parse_nested_expr(p))
        if !accept_symbol(p, ",") do break
    }
    end := expect_symbol(p, "}")
    span := span_between(open_b.span, end.span)

    init: []ExprId // nil for `{}`
    if len(elems) > 0 do init = elems[:]

    if is_slice do return add_expr(SliceLit{ty=t, initialiser=init}, span) // OPUS-5.5

    // OPUS-5.5
    if infer_size {
        if len(elems) == 0 {
            fail_at(p, span, "`[?]` takes its size from the elements, and a fixed size array can't be empty. Give at least one element, or write `[]T{}` for an empty slice.")
        }
        size = len(elems)
    }

    // with a constant-expression size the resolver does this check
    if size_expr == nil && len(elems) > size {
        fail_at(p, span, "too many elements in array initialiser")
    }

    return add_expr(FixedSizeArray{size=size, size_expr=size_expr, ty=t, initialiser=init}, span)
}
// "123", "0xff", "0XFF", "0b101". Hex/binary use the full 64 bits
// (0xFFFFFFFFFFFFFFFF == -1); decimal must fit in i64.
parse_integer_literal :: proc(text: string) -> (n: i64, ok: bool) {
    base: u64 = 10
    digits := text
    if len(text) > 2 && text[0] == '0' {
        switch text[1] {
        case 'x', 'X': base = 16; digits = text[2:]
        case 'b', 'B': base = 2;  digits = text[2:]
        }
    }
    if len(digits) == 0 do return 0, false

    limit := max(u64) if base != 10 else u64(max(i64))
    v: u64
    for ch in digits {
        d := hex_digit_val(byte(ch))
        if d < 0 || u64(d) >= base do return 0, false
        if v > (limit - u64(d)) / base do return 0, false // overflow
        v = v * base + u64(d)
    }
    return i64(v), true
}
// The size inside `[N]T` / `[N]T{...}`; the "[" is already consumed, the
// "]" is left for the caller. A plain number literal stays a plain int,
// anything else is parsed as an expression and folded by the resolver.
parse_array_size :: proc(p: ^Parser) -> (size: int, expr: Maybe(ExprId)) {
    n := current_token(p)
    if n.kind == .Number && is_symbol(next_token(p), "]") {
        consume_token(p)
        size64, ok := parse_integer_literal(n.text)
        if !ok do fail_at(p, n.span, "Invalid array size.")
        return int(size64), nil
    }
    return 0, parse_binop(p, 0)
}

parse_binop :: proc(p: ^Parser, min_prec: int) -> ExprId {
    lhs := parse_compiler_op(p)
    start := span_of(lhs).start

    for {
        op := current_token(p)
        prec := op_precedence(op)
        if prec < min_prec do break

        consume_token(p)
        next_min := prec if op_is_right_assoc(op) else prec + 1
        rhs := parse_binop(p, next_min)

        kind, _ := op_kind(op)
        lhs = add_expr(
            Binop{kind=kind, left=lhs, right=rhs},
            Span{file_name=current_file, start=start, end=span_of(rhs).end},
        )
    }
    return lhs
}

// `cast(T) x` / `transmute(T) x`
parse_compiler_op :: proc(p: ^Parser) -> ExprId {
    tok := current_token(p)
    if tok.kind != .Cast && tok.kind != .Transmute {
        return parse_unary(p)
    }
    consume_token(p)
    expect_symbol(p, "(")
    ty := parse_type(p)
    expect_symbol(p, ")")
    target := parse_compiler_op(p)

    e: Expr
    if tok.kind == .Cast {
        e = Cast{to=ty, target=target} // OPUS-5.6: named fields, Cast has a third one now
    } else {
        e = Transmute{ty, target}
    }
    return add_expr(e, Span{file_name=current_file, start=tok.span.start, end=span_of(target).end})
}

parse_unary :: proc(p: ^Parser) -> ExprId {
    t := current_token(p)
    /* if is_symbol(t, "+") { // no-op
        consume_token(p)
        return parse_compiler_op(p)
    } */ // what?
    if is_symbol(t, "&") || is_symbol(t, "!") || is_symbol(t, "-") {
        consume_token(p)
        operand := parse_compiler_op(p) // so `-cast(T) x` works
        e: Expr
        switch t.text {
        case "&": e = Reference{operand}
        case "!": e = UnNot{operand}
        case:     e = UnNegative{operand}
        }
        return add_expr(e, Span{file_name=current_file, start=t.span.start, end=span_of(operand).end})
    }
    return parse_postfix(p)
}

parse_postfix :: proc(p: ^Parser) -> ExprId {
    t := parse_primary(p)
    for {
        start := span_of(t).start
        if turbofish_ahead(p) > 0 {
            // `f::<A, B>(..)`: the type args must be followed by a call
            targs, tspan := parse_type_args(p)
            t = add_expr(
                GenericInst{target=t, args=targs},
                Span{file_name=current_file, start=start, end=tspan.end},)
        } else if is_symbol(current_token(p), "(") && !current_token(p).nl_before {
            t = parse_call(p, t)
        } else if is_symbol(current_token(p), ".") {
            // OPUS-5.5: `.(type)` was the old variant switch subject; `switch v := u` replaced it.
            if is_type_suffix_at(p, 0) {
                fail_at(p, current_token(p).span,
                    "`.(type)` isn't used any more: write `switch v := u { case .name: ... }` to get each variant's payload, or `switch u { ... }` without one.")
            }
            consume_token(p)
            ident := expect_ident(p)
            t = add_expr(
                FieldAccess{target=t, field=ident.text},
                Span{file_name=current_file, start=start, end=ident.span.end},
            )
        } else if is_symbol(current_token(p), "[") && !current_token(p).nl_before {
            t = parse_index_or_slice(p, t)
        } else if is_symbol(current_token(p), "^") {
            caret := consume_token(p)
            t = add_expr(Deref{t}, Span{file_name=current_file, start=start, end=caret.span.end})
        } else do break
    }
    return t
}

parse_primary :: proc(p: ^Parser) -> ExprId {
    tok := current_token(p)

    #partial switch tok.kind {
    case .Keyword:
        if tok.kw == .Fn do return parse_fn_lit(p)
    case .Symbol:
        if tok.text == "(" do return parse_paren_expr(p)
        if tok.text == "." do return parse_implicit_selector(p)
        if tok.text == "@" do return parse_comptime_expr(p) // OPUS-5.5: @type_id / @size_of / @type_info
    // ASTRA-6.2 An apostrophe in expression position still needs a closing quote.
    case .Label: fail_at(p, tok.span, "unterminated character literal")
    case .Ident:
        consume_token(p)
        return add_expr(Symbol{tok.text}, tok.span)
    case .Number:
        consume_token(p)
        return add_expr(Number{tok.text}, tok.span)
    case .String: // OPUS-5.6: was only accepted by parse_expr
        consume_token(p)
        return add_expr(String{s=tok.text}, tok.span)
    case .True:
        consume_token(p)
        return add_expr(BoolLitTrue{}, tok.span)
    case .False:
        consume_token(p)
        return add_expr(BoolLitFalse{}, tok.span)
    case .Len:
        consume_token(p)
        expect_symbol(p, "(")
        e := parse_expr(p)
        close := expect_symbol(p, ")")
        return add_expr(Len{e}, span_between(tok.span, close.span))
    case .TypeInfoOf:
        consume_token(p)
        expect_symbol(p, "(")
        e := parse_expr(p)
        close := expect_symbol(p, ")")
        return add_expr(TypeInfoOf{e}, span_between(tok.span, close.span))
    // OPUS-5.5: plain `size_of(..)` and `type_id(..)` were removed; they are
    // only written `@size_of(..)` and `@type_id(..)` (parse_comptime_expr).
    }
    fail_at(p, tok.span, fmt.tprintf("Expected an expression, found %s (invalid primary token).", token_description(p)))
}

// `.RED`: an enum member, the enum type comes from the expected type.
// A leading `.` can only start this: `a.b` is handled in parse_postfix, where
// the `.` follows a primary.
parse_implicit_selector :: proc(p: ^Parser) -> ExprId {
    dot := consume_token(p) // "."
    if current_token(p).kind != .Ident {
        fail_at(p, current_token(p).span, "Expected an enum member name after `.`.")
    }
    ident := consume_token(p)
    return add_expr(ImplicitSelector{field=ident.text}, span_between(dot.span, ident.span))
}

parse_paren_expr :: proc(p: ^Parser) -> ExprId {
    open := consume_token(p)
    e := parse_nested_expr(p)
    close := expect_symbol(p, ")")
    // the parens' span replaces the inner span (handy for binop spans)
    set_expr_span(e, span_between(open.span, close.span))
    return e
}

parse_call :: proc(p: ^Parser, target: ExprId) -> ExprId {
    consume_token(p) // "("
    args := new_list(FnCallArg)
    seen_named := false
    for !is_symbol(current_token(p), ")") {
        arg := FnCallArg{}
        // `name = expr`; positional args must all come before these
        if current_token(p).kind == .Ident && is_symbol(next_token(p), "=") {
            n := consume_token(p)
            consume_token(p) // "="
            arg.name = n.text
            arg.name_span = n.span
            seen_named = true
        } else if seen_named {
            fail_at(p, current_token(p).span, "Positional arguments can't come after named arguments.")
        }
        arg.expr = parse_nested_expr(p)
        append(&args, arg)
        if !accept_symbol(p, ",") do break
    }
    end := expect_symbol(p, ")")
    return add_expr(
        FnCall{target=target, args=args},
        Span{file_name=current_file, start=span_of(target).start, end=end.span.end},
    )
}

// `t[i]`, `t[a:b]`, `t[:b]`, `t[a:]`, `t[:]`
parse_index_or_slice :: proc(p: ^Parser, t: ExprId) -> ExprId {
    consume_token(p) // "["
    slice := TakeSlice{target=t, empty_start=true, empty_end=true}
    first: ExprId
    if !is_symbol(current_token(p), ":") {
        first = parse_nested_expr(p)
        slice.start = first
        slice.empty_start = false
    }
    is_slice := accept_symbol(p, ":")
    if is_slice && !is_symbol(current_token(p), "]") {
        slice.end = parse_nested_expr(p)
        slice.empty_end = false
    }
    end := expect_symbol(p, "]") // errors on `a[1 2`

    span := Span{file_name=current_file, start=span_of(t).start, end=end.span.end}
    if is_slice {
        return add_expr(slice, span)
    }
    return add_expr(Index{target=t, index=first}, span)
}

// fn(params): ret { ... }      block body
// fn(params): ret => expr      expression body
parse_fn_lit :: proc(p: ^Parser) -> ExprId {
    kw := consume_token(p) // "fn"

    lit := FnLit{}
    lit.signature = parse_params_dec(p)

    // the body is a fresh context: struct literals are fine in here even if
    // the lambda sits inside an `if`/`while` condition.
    prev := p.ignore_struct_lit
    p.ignore_struct_lit = false
    defer p.ignore_struct_lit = prev

    end_pos: int
    if is_fat_arrow(p) {
        // OPUS-5.5: shared with named functions, see parse_arrow_body
        lit.block, end_pos = parse_arrow_body(p, lit.signature)
    } else if is_symbol(current_token(p), "{") {
        lit.block = parse_block(p)
        end_pos = prev_token_span(p).end // the closing "}"
    } else {
        fail_at(p, current_token(p).span, "Expected '{' or '=>' after function literal signature.")
    }

    lit.span = {start=kw.span.start, end=end_pos}
    return add_expr(lit, lit.span)
}

// OPUS-5.5: `=> expr` body, shared by `fn name(..)` and `fn(..)` literals. The current
// token is the arrow. With a result type the expression is returned
// (`=> a, b` returns several values); without one it is run as a statement,
// so `fn log(x: int) => println(x)` works. Returns the body and where it ends.
parse_arrow_body :: proc(p: ^Parser, sig: FnDecSignature) -> (Block, int) {
    consume_fat_arrow(p)
    e := parse_expr(p)
    stmts := new_list(StmtId)

    if sig.ret_ty == nil {
        append(&stmts, add_stmt(Stmt(e), span_of(e)))
        return Block{stmts=stmts[:]}, span_of(e).end
    }

    multiple := is_symbol(current_token(p), ",")
    if multiple {
        values := parse_value_tail(p, e)
        parts := make([]FieldInit, len(values))
        for value, i in values do parts[i] = FieldInit{value, span_of(value)}
        e = add_expr(AggregateLit{positional=parts}, span_between(span_of(e), prev_token_span(p)))
    }
    append(&stmts, add_stmt(Return{expr=e, multiple=multiple}, span_of(e)))
    return Block{stmts=stmts[:]}, span_of(e).end
}

// Current token is an ident followed by `::<`: how many tokens ahead is the
// token right after the matching `>`? -1 if there is none. Only reads tokens,
// so it can't panic like parse_type would.
generic_args_end :: proc(p: ^Parser) -> int {
    if current_token(p).kind != .Ident do return -1
    k := turbofish_at(p, 1)
    if k == 0 do return -1

    depth := 1
    for i := 1 + k; ; i += 1 {
        t := peek_token(p, i)
        if t.kind == .EOF || is_symbol(t, ";") do return -1
        switch {
        case is_symbol(t, "<"):  depth += 1
        case is_symbol(t, ">"), is_symbol(t, ">="): depth -= 1
        case is_symbol(t, ">>"): depth -= 2
        }
        if depth < 0 do return -1
        if depth == 0 do return i + 1
    }
}

// `Name::<T>{`: a generic struct literal.
is_generic_lit_ahead :: proc(p: ^Parser) -> bool {
    e := generic_args_end(p)
    return e >= 0 && is_symbol(peek_token(p, e), "{")
}

// Syntax that can only be a type, never an expression.
// OPUS-5.5: + `struct` and `union`, so `@type_id(struct { x: i64 })` and
// `@size_of(union tagged { ... })` work like `@type_id(enum { a })` already did.
// ASTRA-6.2 Allow the target word inside type queries.
starts_type_only :: proc(p: ^Parser) -> bool {
    t := current_token(p)
    return (is_symbol(t, "@") && next_token(p).text == "target_unsigned_word") ||
           is_symbol(t, "^") || is_symbol(t, "[") || is_symbol(t, "$") ||
           is_kw(t, .Fn) || is_kw(t, .Enum) || t.kind == .Any ||
           is_kw(t, .Struct) || is_kw(t, .Union) // OPUS-5.5
}

// `Box::<i32>`, `Pair::<[]i64, $T>`: `Name::<..>` that is not followed by a
// call or a struct literal can only be a type.
type_args_ahead :: proc(p: ^Parser) -> bool {
    e := generic_args_end(p)
    if e < 0 do return false
    after := peek_token(p, e)
    return !is_symbol(after, "(") && !is_symbol(after, "{")
}

// OPUS-5.5: only the @ forms exist now.
// Argument of `@size_of(..)` / `@type_id(..)`: a type, or an expression
// (a bare type name parses as a Symbol, the resolver sorts it out).
parse_type_or_expr :: proc(p: ^Parser) -> (t: Maybe(TypeSpecifier), e: Maybe(ExprId)) {
    if starts_type_only(p) || type_args_ahead(p) {
        return parse_type(p), nil
    }
    return nil, parse_expr(p)
}

// ===========================================================================
// Turbofish / generics
// ===========================================================================

// How many tokens the `::<` opener takes at offset n (`::` may be lexed as
// one symbol or two), 0 if there is none.
turbofish_at :: proc(p: ^Parser, n: int) -> int {
    if is_symbol(peek_token(p, n), "::") && is_symbol(peek_token(p, n + 1), "<") do return 2
    if is_symbol(peek_token(p, n), ":") && is_symbol(peek_token(p, n + 1), ":") &&
       is_symbol(peek_token(p, n + 2), "<") { return 3 }
    return 0
}

turbofish_ahead :: proc(p: ^Parser) -> int {
    return turbofish_at(p, 0)
}

// `::<A, B>` at a call site or after a type name.
parse_type_args :: proc(p: ^Parser) -> ([]TypeSpecifier, Span) {
    start := current_token(p).span.start
    tb := turbofish_ahead(p)
    for _ in 0..<tb { consume_token(p); }

    list := new_list(TypeSpecifier)
    for !is_symbol(current_token(p), ">") {
        append(&list, parse_type(p))
        if !accept_symbol(p, ",") do break
    }
    close := current_token(p)
    if len(list) == 0 do fail_at(p, close.span, "Expected at least one type argument.")
    expect_close_angle(p)
    return list[:], Span{file_name=current_file, start=start, end=close.span.end}
}

// `::<$K, $V>` in `fn name::<$K, $V>(..)` and `struct Name::<$T, $G> {..}`.
// Returns nil if there is none.
parse_generic_params :: proc(p: ^Parser) -> []GenericParam {
    skip := turbofish_ahead(p)
    if skip == 0 do return nil
    for _ in 0..<skip do consume_token(p)

    list := new_list(GenericParam)
    for !is_symbol(current_token(p), ">") {
        expect_symbol(p, "$")
        n := expect_ident(p)
        append(&list, GenericParam{name=n.text, span=n.span})
        if !accept_symbol(p, ",") do break
    }
    if len(list) == 0 do fail_at(p, current_token(p).span, "Expected at least one type parameter name.")
    expect_close_angle(p)
    return list[:]
}

// ===========================================================================
// Types
// ===========================================================================

type_specifier_span :: proc(t: TypeSpecifier) -> Span {
    switch v in t {
    case UnionSpecifier:        return v.span
    case StructSpecifier:       return v.span
    case EnumSpecifier:         return v.span
    case BaseType:              return v.span
    case PointerType:           return v.span
    case SliceSpecifier:        return v.span
    case FixedArreySpecifier:   return v.span
    case AnySpecifier:          return v.span
    case FnSpecifier:           return v.span
    case GenericSpecifier:      return v.span
    case GenericInstSpecifier:  return v.span
    }
    panic("impl")
}

// All names in an `a, b: T` group share T; only the first may declare a `$T`.
share_type :: proc(ty: TypeSpecifier, index: int) -> TypeSpecifier {
    if index == 0 { return ty }
    #partial switch k in ty {
    case GenericSpecifier: return BaseType{ident=k.name, span=k.span}
    case PointerType:
        v := new(TypeSpecifier)
        v^ = share_type(k.ptr^, index)
        return PointerType{ v, k.span }
    case SliceSpecifier:
        v := new(TypeSpecifier)
        v^ = share_type(k.base^, index)
        return SliceSpecifier{ v, k.span }
    case BaseType: return ty
    case StructSpecifier: {
        nt := k
        for f, i in nt.fields {
            nt.fields[i] = { name=f.name, t = share_type(f.t, index), span = f.span }
        }
        return nt
    }
    case FnSpecifier: {
        nt := k
        assert(len(nt.generics) == 0)
        for f, i in nt.params {
            f := f
            f.t = share_type(f.t, index)
            nt.params[i] = f
        }
        if t, ok := nt.ret_ty.(TypeSpecifier); ok {
            nt.ret_ty = share_type(t, index)
        }
        if nt.is_variadic {
            nt.variadic_ty = share_type(nt.variadic_ty, index)
        }
    }
    case: debugln(k); panic("impl")
    }
    return ty
}

parse_boxed_type :: proc(p: ^Parser) -> ^TypeSpecifier {
    b := new(TypeSpecifier, allocator=context.allocator)
    b^ = parse_type(p)
    return b
}

// ASTRA-6.2 Parse the target word as a concrete unsigned integer type.
parse_type :: proc(p: ^Parser) -> TypeSpecifier {
    tok := current_token(p)

    switch {
    case is_symbol(tok, "@") && next_token(p).text == "target_unsigned_word":
        consume_token(p)
        name := consume_token(p)
        return BaseType{ident = target_unsigned_word(), span = span_between(tok.span, name.span)}

    case is_symbol(tok, "$"):
        consume_token(p)
        n := expect_ident(p)
        return GenericSpecifier{name=n.text, span=span_between(tok.span, n.span)}

    case tok.kind == .Ident:
        return parse_named_type(p)

    case is_kw(tok, .Fn):
        consume_token(p)
        sig := new(FnDecSignature, context.allocator)
        // ASTRSA<GPT-6>: A comma after a callback type belongs to the enclosing list.
        sig^ = parse_params_dec(p, false)
        return FnSpecifier{span=tok.span, signature=sig}

    case is_symbol(tok, "["):
        consume_token(p)
        if accept_symbol(p, "]") { // slice
            base := parse_boxed_type(p)
            return SliceSpecifier{base=base, span=Span{file_name=current_file, start=tok.span.start, end=type_specifier_span(base^).end}}
        }
        // OPUS-5.5: a type has no elements to count
        if is_symbol(current_token(p), "?") {
            fail_at(p, current_token(p).span, "`[?]` only works in an array literal like `[?]i64{1, 2, 3}`, where the elements give the size. Write the size in a type.")
        }
        size, size_expr := parse_array_size(p)
        expect_symbol(p, "]")
        base := parse_boxed_type(p)
        return FixedArreySpecifier{
            size=size, size_expr=size_expr, base=base,
            span=Span{file_name=current_file, start=tok.span.start, end=type_specifier_span(base^).end},
        }

    case is_symbol(tok, "^"):
        consume_token(p)
        base := parse_boxed_type(p)
        return PointerType{ptr=base, span=Span{file_name=current_file, start=tok.span.start, end=type_specifier_span(base^).end}}

    case is_kw(tok, .Struct):
        consume_token(p)
        fields, close := parse_struct_body(p)
        return StructSpecifier{fields=fields, span=span_between(tok.span, close.span)}

    case is_kw(tok, .Union):
        consume_token(p)
        // OPUS-5.5: `union tagged { ... }` is an anonymous tagged union. In a type
        // there is no name, so a word after `union` can only be `tagged`.
        tagged := current_token(p).kind == .Ident && current_token(p).text == "tagged"
        if tagged do consume_token(p)
        if !is_symbol(current_token(p), "{") {
            fail_at(p, current_token(p).span,
                fmt.tprintf("Expected \"{{\" or \"tagged {{\" after `union`, found %s.", token_description(p)))
        }
        fields, close := parse_struct_body(p)
        return UnionSpecifier{fields=fields, span=span_between(tok.span, close.span), tagged=tagged} // OPUS-5.5: + tagged

    case is_kw(tok, .Enum):
        consume_token(p)
        backing, members, close := parse_enum_body(p)
        return EnumSpecifier{backing=backing, members=members, span=span_between(tok.span, close.span)}

    case tok.kind == .Any:
        consume_token(p)
        return AnySpecifier{span=tok.span}
    }
    fail_at(p, tok.span, "Invalid token in type specifier.")
}

// `Name` or `Name::<args>` (generic struct instance)
parse_named_type :: proc(p: ^Parser) -> TypeSpecifier {
    name := consume_token(p)
    tb := turbofish_ahead(p)
    if tb == 0 {
        return BaseType{ident=name.text, span=name.span}
    }
    for _ in 0..<tb do consume_token(p) // "::<"

    if is_symbol(current_token(p), ">") {
        fail_at(p, current_token(p).span, "Expected at least one generic argument.")
    }
    args := new_list(TypeSpecifier)
    for {
        append(&args, parse_type(p))
        if !accept_symbol(p, ",") do break
    }
    close := current_token(p)
    expect_close_angle(p)
    return GenericInstSpecifier{name=name.text, args=args, span=span_between(name.span, close.span)}
}

// `a` or `a, b, c` (the names of a `a, b: type` group). The caller expects
// the ":" afterwards.
parse_ident_group :: proc(p: ^Parser) -> [dynamic]Token {
    names := new_list(Token)
    append(&names, expect_ident(p))
    for accept_symbol(p, ",") {
        append(&names, expect_ident(p))
    }
    return names
}

// `{ a, b: T, c: U }`; returns the fields and the closing brace token
parse_struct_body :: proc(p: ^Parser) -> (fields: []StructField, close: Token) {
    expect_symbol(p, "{")
    out := new_list(StructField)
    for !is_symbol(current_token(p), "}") {
        names := parse_ident_group(p)
        expect_symbol(p, ":")
        ty := parse_type(p)
        for n, i in names {
            append(&out, StructField{name=n.text, t=share_type(ty, i), span=n.span})
        }
        if !accept_symbol(p, ",") do break
    }
    close = current_token(p)
    expect_symbol(p, "}")
    return out[:], close
}

// `{ A, B = 5, C }` with an optional backing type first: `: u8 { A, B }`.
// The `enum` keyword (and the name, for items) is already consumed. Member
// values are kept as expressions, the resolver folds them. Returns the
// backing type (nil if absent), the members and the closing brace token.
parse_enum_body :: proc(p: ^Parser) -> (backing: ^TypeSpecifier, members: []EnumMember, close: Token) {
    if accept_symbol(p, ":") {
        backing = parse_boxed_type(p)
    }
    open := expect_symbol(p, "{")

    out := new_list(EnumMember)
    for !is_symbol(current_token(p), "}") {
        n := expect_ident(p)
        for m in out {
            if m.name == n.text do fail_at(p, n.span, "Duplicate enum member.")
        }
        value: Maybe(ExprId)
        if accept_symbol(p, "=") {
            value = parse_nested_expr(p)
        }
        append(&out, EnumMember{name=n.text, span=n.span, value=value})
        if !accept_symbol(p, ",") do break
    }
    close = current_token(p)
    expect_symbol(p, "}")
    if len(out) == 0 {
        fail_at(p, span_between(open.span, close.span), "An enum needs at least one member.")
    }
    return backing, out[:], close
}

// ===========================================================================
// Statements
// ===========================================================================

parse_block :: proc(p: ^Parser) -> Block {
    // ASTRA-6.2 Identify each lexical block independently of parser stack addresses.
    scope := p.i
    expect_symbol(p, "{")
    prev := p.ignore_struct_lit
    p.ignore_struct_lit = false
    stmts := new_list(StmtId)
    for !is_symbol(current_token(p), "}") && current_token(p).kind != .EOF {
        if accept_symbol(p, ";") do continue // stray `;`
        // ASTRA-6.2 Resume at the next statement after malformed input.
        parse_list_entry(p, nil, &stmts, true, scope)
    }
    expect_symbol(p, "}")
    p.ignore_struct_lit = prev
    return Block{stmts=stmts[:]}
}

// ASTRA-6.2 Accept a pointer slice as the start of an indexed assignment.
parse_stmt :: proc(p: ^Parser, prefix: ^[dynamic]StmtId) -> StmtId {
    tok := current_token(p)
    next := next_token(p)

    switch {
    // `f::<T>(..)` may be lexed as `f` `:` `:` `<`, so rule that out for `:`
    // ASTRA-6.2 The prefix names the complete control statement.
    case tok.kind == .Label:
        if !is_kw(next, .If) && !is_kw(next, .Switch) && !is_kw(next, .For) && !is_kw(next, .While) {
            fail_at(p, tok.span, "Expected if, switch, for or while after a label.")
        }
        consume_token(p)
        id := parse_stmt(p, prefix)
        get_ctx().control_labels[id] = tok.text
        return id
    case tok.kind == .Ident && (is_symbol(next, ":=") ||
            (is_symbol(next, ":") && turbofish_at(p, 1) == 0)):
        return parse_var_dec(p)
    case is_kw(tok, .Return):   return parse_return(p)
    case is_kw(tok, .If):       return parse_if(p)
    case is_kw(tok, .While):    return parse_while(p)
    case is_kw(tok, .For):      return parse_for(p)
    case is_kw(tok, .Break), is_kw(tok, .Continue):
        return parse_loop_jump(p)
    case is_kw(tok, .Switch):   return parse_switch(p, prefix) // OPUS-5.5: switch statement
    case is_symbol(tok, "@") && next.text != "slice": return parse_comptime_stmt(p)  // OPUS-5.5: @if / @switch / @assert in a body
    case is_kw(tok, .Case):                                    // OPUS-5.5: clear error for a stray case
        fail_at(p, tok.span, "`case` is only valid inside a `switch { ... }`.")
    }
    return parse_expr_stmt(p, prefix)
}

// OPUS-5.5: is the token n ahead the start of `.(type)`? Only used to point
// old code at `switch v := u`.
is_type_suffix_at :: proc(p: ^Parser, n: int) -> bool {
    return is_symbol(peek_token(p, n), ".") &&
           is_symbol(peek_token(p, n + 1), "(") &&
           peek_token(p, n + 2).kind == .Ident && peek_token(p, n + 2).text == "type" &&
           is_symbol(peek_token(p, n + 3), ")")
}

// OPUS-5.5: the `switch` statement.
//
//   switch x { case 1, 2: a(); case .idle: b(); case: c() }
//   switch v := event { case .reading: use(v.channel); case: other() }
//
// No fallthrough: the first matching case runs, then the switch is done.
// `case:` is the default and may sit anywhere. The subject is evaluated once.
// `break`/`continue` in a case refer to the enclosing loop.
//
// OPUS-5.5: `v :=` makes it a variant switch (was `v := u.(type)`): the
// subject must be a tagged union (named or anonymous) and every case names
// variants. A case naming one variant binds v to that variant's payload; a
// case naming several, and `case:`, bind v to the union. Without `v :=`, a
// tagged union subject still works: `case .name:` compares the tag.
//
// It is lowered here into what already exists:
//   $switchN := subject
//   if $switchN == 1 || $switchN == 2 { a() } else if ... else { c() }
// The temporary goes into `prefix`, the statement list being parsed.
parse_switch :: proc(p: ^Parser, prefix: ^[dynamic]StmtId) -> StmtId {
    kw := consume_token(p) // "switch"
    if prefix == nil do fail_at(p, kw.span, "A switch can only appear inside a function body.")

    bind: Maybe(Token)
    if current_token(p).kind == .Ident && is_symbol(next_token(p), ":=") {
        bind = consume_token(p)
        consume_token(p) // ":="
    }

    subject := parse_condition(p)

    // OPUS-5.5: the binding marks a variant switch (was the `.(type)` suffix)
    by_variant := bind != nil

    tmp := fmt.aprintf("$switch%d", kw.span.start)
    append(prefix, add_stmt(VarDec{name=tmp, value=subject, variant_switch=by_variant}, span_of(subject)))

    expect_symbol(p, "{")
    prev_ignore := p.ignore_struct_lit
    p.ignore_struct_lit = false
    defer p.ignore_struct_lit = prev_ignore

    alts := new_list(AltCon)
    default_block: Maybe(Block)
    seen := make(map[string]bool)

    for accept_symbol(p, ";") {}
    for !is_symbol(current_token(p), "}") {
        if !is_current_kw(p, .Case) {
            fail_at(p, current_token(p).span, fmt.tprintf("Expected `case` or `}` in a switch, found %s.", token_description(p)))
        }
        case_kw := consume_token(p)

        values := parse_case_values(p, by_variant, &seen) // OPUS-5.5: shared with @switch
        expect_symbol(p, ":")

        stmts := new_list(StmtId)
        if b, ok := bind.?; ok {
            payload := add_expr(Symbol{tmp}, b.span)
            if len(values) == 1 {
                variant := get_expr(values[0]).(ImplicitSelector).field
                // OPUS-5.5: the case already tested the tag, so read the payload directly
                // (was `$switchN.variant.value` through the old {ok, value} pair)
                payload = add_expr(FieldAccess{target=payload, field=variant, variant_read=.Known}, b.span)
            }
            append(&stmts, add_stmt(VarDec{name=b.text, value=payload}, b.span))
        }
        parse_case_stmts(p, &stmts) // OPUS-5.5: shared with @switch
        block := Block{stmts=stmts[:]}

        if len(values) == 0 {
            if default_block != nil do fail_at(p, case_kw.span, "A switch can only have one `case:`.")
            default_block = block
            continue
        }

        // $switchN == a || $switchN == b ...
        cond: ExprId
        for v, i in values {
            cmp := add_expr(Binop{kind=.Equal, left=add_expr(Symbol{tmp}, span_of(v)), right=v}, span_of(v))
            cond = cmp if i == 0 else add_expr(Binop{kind=.LogicalOr, left=cond, right=cmp}, span_between(span_of(values[0]), span_of(v)))
        }
        append(&alts, AltCon{cond, block})
    }
    expect_symbol(p, "}")

    s := IfElse{}
    if len(alts) == 0 {
        // only `case:` (or nothing): it always runs
        s.base_cond = add_expr(BoolLitTrue{}, kw.span)
        s.base_block = default_block.? or_else Block{}
    } else {
        s.base_cond = alts[0].cond
        s.base_block = alts[0].block
        s.alt = alts[1:]
        if d, ok := default_block.?; ok {
            s.has_else_block = true
            s.else_block = d
        }
    }
    return add_stmt(s, kw.span)
}

// OPUS-5.5: `a, b, c` before a case's `:` (nothing for `case:`).
parse_case_values :: proc(p: ^Parser, by_variant: bool, seen: ^map[string]bool) -> []ExprId {
    values := new_list(ExprId)
    if is_symbol(current_token(p), ":") do return values[:]
    for {
        v := parse_nested_expr(p)
        check_case_value(p, v, by_variant, seen)
        append(&values, v)
        if !accept_symbol(p, ",") do break
    }
    return values[:]
}

// OPUS-5.5: a case's statements, up to the next `case` or the closing `}`.
parse_case_stmts :: proc(p: ^Parser, stmts: ^[dynamic]StmtId) {
    // ASTRA-6.2 Each case owns its own statement list.
    scope := p.i
    for !is_current_kw(p, .Case) && !is_symbol(current_token(p), "}") && current_token(p).kind != .EOF {
        if accept_symbol(p, ";") do continue
        parse_list_entry(p, nil, stmts, true, scope)
    }
}

// OPUS-5.5: variant switches only take `.name`; literal values may not repeat.
check_case_value :: proc(p: ^Parser, v: ExprId, by_variant: bool, seen: ^map[string]bool) {
    key: string
    #partial switch e in get_expr(v) {
    case ImplicitSelector: key = fmt.aprintf(".%s", e.field)
    case Number:           key = e.text
    case String:           key = fmt.aprintf("%q", e.s)
    case BoolLitTrue:      key = "true"
    case BoolLitFalse:     key = "false"
    }
    if by_variant && !strings.has_prefix(key, ".") {
        fail_at(p, span_of(v), "In a `switch v := u` each case names a variant of u: `case .name:`.") // OPUS-5.5: was "In a `.(type)` switch"
    }
    if key == "" do return
    if key in seen do fail_at(p, span_of(v), fmt.tprintf("Duplicate case `%s` in switch.", key))
    seen[key] = true
}

// `name := expr` or `name: type = expr`
parse_var_dec :: proc(p: ^Parser) -> StmtId {
    name := consume_token(p)
    ty: Maybe(TypeSpecifier)
    if !accept_symbol(p, ":=") {
        expect_symbol(p, ":")
        ty = parse_type(p)
        expect_symbol(p, "=")
    }
    value := parse_expr(p)
    return add_stmt(VarDec{name=name.text, type=ty, value=value}, span_between(name.span, end_stmt(p)))
}

// OPUS-5.5: `braceless` is set for `if c return` (no braces). There a bare
// `return` also ends at a newline or an `else`, since no `}` follows it.
parse_return :: proc(p: ^Parser, braceless := false) -> StmtId {
    kw := consume_token(p)
    // a bare `return` is followed by `;` or the end of the block
    cur := current_token(p) // OPUS-5.5
    // OPUS-5.6: `return fn(..)` returns a function; it was read as a bare return
    if cur.kind == .Keyword && (!is_kw(cur, .Fn) || cur.nl_before) {
        return add_stmt(Return{}, cur.span)
    }
    bare_end := braceless && (cur.nl_before || is_kw(cur, .Else) || cur.kind == .EOF) // OPUS-5.5
    if is_symbol(current_token(p), ";") || is_symbol(current_token(p), "}") || bare_end { // OPUS-5.5: `|| bare_end`
        return add_stmt(Return{expr=nil}, span_between(kw.span, end_stmt(p)))
    }
    e := parse_expr(p)
    multiple := is_symbol(current_token(p), ",")
    if multiple {
        values := parse_value_tail(p, e)
        parts := make([]FieldInit, len(values))
        for value, i in values do parts[i] = FieldInit{value, span_of(value)}
        e = add_expr(AggregateLit{positional=parts}, span_between(span_of(e), prev_token_span(p)))
    }
    return add_stmt(Return{expr=e, multiple=multiple}, span_between(kw.span, end_stmt(p)))
}

parse_if :: proc(p: ^Parser) -> StmtId {
    tok := consume_token(p) // "if"
    s := IfElse{}
    s.base_cond = parse_condition(p)
    s.base_block = parse_branch_body(p) // OPUS-5.5: was parse_block

    alts := new_list(AltCon)
    for is_current_kw(p, .Else) && is_kw(next_token(p), .If) {
        consume_token(p) // else
        consume_token(p) // if
        cond := parse_condition(p)
        append(&alts, AltCon{cond, parse_branch_body(p)}) // OPUS-5.5: was parse_block
    }
    s.alt = alts[:]

    // ASTRA-6.2 A prefix on else names only that branch, including a following if chain.
    if current_token(p).kind == .Label && is_kw(next_token(p), .Else) {
        label := consume_token(p)
        consume_token(p)
        branch: StmtId
        if is_current_kw(p, .If) {
            branch = parse_if(p)
        } else {
            body := parse_branch_body(p)
            always := add_expr(BoolLitTrue{}, label.span)
            branch = add_stmt(IfElse{base_cond = always, base_block = body}, label.span)
        }
        get_ctx().control_labels[branch] = label.text
        s.else_block = Block{stmts = make([]StmtId, 1)}
        s.else_block.stmts[0] = branch
        s.has_else_block = true
    } else if is_current_kw(p, .Else) {
        consume_token(p)
        s.else_block = parse_branch_body(p) // OPUS-5.5: was parse_block
        s.has_else_block = true
    }
    return add_stmt(s, tok.span)
}

// OPUS-5.5: the body of an if / else if / else. Either a `{ ... }` block, or a
// single `return`, `break` or `continue` without braces:
//
//   if n < 0 return 0
//   if i == skip continue
//   if done break
//   if a return 1 else if b return 2 else return 3
//
// Only these three are allowed braceless: after a condition, `-x`, `(x)` or
// `[x]` would read as part of the condition, so other statements need braces.
parse_branch_body :: proc(p: ^Parser) -> Block {
    tok := current_token(p)
    if !is_kw(tok, .Return) && !is_kw(tok, .Break) && !is_kw(tok, .Continue) {
        return parse_block(p)
    }
    prev := p.ignore_struct_lit
    p.ignore_struct_lit = false // `if c return Point{1, 2}`
    defer p.ignore_struct_lit = prev
    stmts := new_list(StmtId)
    if is_kw(tok, .Return) {
        append(&stmts, parse_return(p, braceless = true))
    } else {
        append(&stmts, parse_loop_jump(p))
    }
    return Block{stmts=stmts[:]}
}

parse_while :: proc(p: ^Parser) -> StmtId {
    tok := consume_token(p) // "while"
    cond := parse_condition(p)
    block := parse_block(p)
    return add_stmt(WhileLoop{cond, block}, tok.span)
}

// `for name in expr { ... }`
parse_for :: proc(p: ^Parser) -> StmtId {
    tok := consume_token(p) // "for"

    names: [dynamic]struct{ name: string, span: Span, oid: ObjId}
    d := expect_ident(p) // base one
    append(&names, {d.text, d.span, 0})
    for is_symbol(current_token(p), ",") {
        consume_token(p) // ","
        i := expect_ident(p)
        append(&names, {i.text, i.span, 0})
    }

    if !is_current_kw(p, .In) {
        fail_at(p, current_token(p).span, "Expected \"in\".")
    }
    consume_token(p) // "in"

    expr := parse_condition(p)
    block := parse_block(p)
    return add_stmt(ForLoop{names = names[:], expr = expr, block = block}, tok.span)
}

parse_loop_jump :: proc(p: ^Parser) -> StmtId {
    tok := consume_token(p) // "break" / "continue"
    // ASTRA-6.2 A label on the next line can begin a new statement.
    label := ""
    if current_token(p).kind == .Label && !current_token(p).nl_before {
        label = consume_token(p).text
    }
    span := span_between(tok.span, end_stmt(p))
    if tok.kw == .Break do return add_stmt(BreakStmt{label}, span)
    return add_stmt(ContinueStmt{label}, span)
}

// Recognise a discard only in target position. Ordinary expressions,
// parameters and field names still cannot use a bare underscore.
parse_assignment_target :: proc(p: ^Parser) -> ExprId {
    if is_symbol(current_token(p), "_") {
        blank := consume_token(p)
        return add_expr(Symbol{"_"}, blank.span)
    }
    return parse_expr(p)
}

// Expression statement, `a = b` or `a += b`
parse_expr_stmt :: proc(p: ^Parser, prefix: ^[dynamic]StmtId) -> StmtId {
    discard := is_symbol(current_token(p), "_")
    expr := parse_assignment_target(p)
    start := span_of(expr)
    if is_symbol(current_token(p), ",") {
        return parse_parallel(p, prefix, expr)
    }
    if discard {
        if !accept_symbol(p, "=") && !accept_symbol(p, ":=") {
            fail_at(p, start, "A discard is only valid as an assignment target.")
        }
        value := parse_expr(p)
        return add_stmt(VarDec{name=fmt.aprintf("$discard%d", start.start), value=value},
                        span_between(start, end_stmt(p)))
    }

    if accept_symbol(p, "=") {
        value := parse_expr(p)
        return add_stmt(Assignment{target=expr, value=value}, span_between(start, end_stmt(p)))
    }

    if kind, ok := compound_op_kind(current_token(p)); ok {
        consume_token(p)
        rhs := parse_expr(p)
        end := end_stmt(p)

        // `a += b` is stored as `a = a + b` with `compound` set
        value := add_expr(
            Binop{kind=kind, left=expr, right=rhs},
            span_between(start, span_of(rhs)),
        )
        return add_stmt(
            Assignment{target=expr, value=value, kind=kind, compound=true},
            span_between(start, end),
        )
    }

    return add_stmt(Stmt(expr), span_between(start, end_stmt(p)))
}

// ===========================================================================
// Functions
// ===========================================================================

// Parameters are `name: type`, `name: type = default`, `name := default`
// (type inferred from the default) or a trailing variadic `name: ..type`.
//
// Once a parameter has a default every later one must too, and defaults can't
// be combined with a variadic tail. `any` parameters can't have a default.
// `a, b: type` groups can't have defaults or be variadic.
//
// The default is stored as the expression as written; filling in omitted
// arguments at call sites is left to whoever handles calls. For `name := default`,
// `inferred` is set and `t` is only a placeholder: the type comes from `default`.
// ASTRSA<GPT-6>: Only declarations and function literals own bare result lists.
parse_params_dec :: proc(p: ^Parser, allow_bare_results := true) -> FnDecSignature {
    f := FnDecSignature{}
    params := new_list(FnDecParam)
    seen_default := false
    seen_variadic := false
    expect_symbol(p, "(")

    for !is_symbol(current_token(p), ")") {
        names := parse_ident_group(p)
        name := names[len(names) - 1]
        grouped := len(names) > 1

        ty: TypeSpecifier
        default: Maybe(ExprId)
        inferred := false

        if is_symbol(current_token(p), ":=") {
            if grouped do fail_at(p, current_token(p).span, GROUPED_DEFAULT_MSG)
            consume_token(p)
            inferred = true
            ty = BaseType{ident="", span=name.span} // placeholder
            default = parse_nested_expr(p)
        } else {
            expect_symbol(p, ":")
            if is_symbol(current_token(p), ".") && is_symbol(next_token(p), ".") {
                if grouped do fail_at(p, name.span, "A variadic parameter can't be part of a grouped declaration.")
                consume_token(p)
                consume_token(p)
                f.is_variadic = true
                f.variadic_ty = parse_type(p)
                f.variadic_param_name = name.text
                f.variadic_param_span = name.span
                if seen_variadic {
                    fail_at(p, name.span, "Only one variadic parameter is allowed.")
                }

                if seen_default {
                    fail_at(p, name.span, "A variadic parameter must come before parameters with default values.")
                }

                seen_variadic = true
                if !accept_symbol(p, ",") do break
                continue
            }
            ty = parse_type(p)

            if is_symbol(current_token(p), "=") {
                if grouped do fail_at(p, current_token(p).span, GROUPED_DEFAULT_MSG)
                consume_token(p)
                if _, is_any := ty.(AnySpecifier); is_any {
                    fail_at(p, name.span, "Default values aren't supported for `any` parameters.")
                }
                default = parse_nested_expr(p)
            }
        }

        if default != nil {
            seen_default = true
        } else if seen_default {
            fail_at(p, names[0].span, "A parameter without a default value can't come after one with a default.")
        }

        for n, i in names {
            append(&params, FnDecParam{
                name=n.text, t=share_type(ty, i), span=n.span,
                default=default, inferred=inferred,
            })
        }
        if !accept_symbol(p, ",") do break
    }
    end := expect_symbol(p, ")")
    f.params = params[:]
    if accept_symbol(p, ":") {
        // ASTRSA<GPT-6>: Pass the signature context to the result parser.
        f.ret_ty = parse_result_type(p, allow_bare_results)
    }
    return f
}

// `fn name(..)` or `fn name::<$K, $V>(..)`
parse_fn_signature :: proc(p: ^Parser) -> FnDec {
    kw := consume_token(p) // "fn"
    if !is_kw(kw, .Fn) do fail_at(p, kw.span, "Expected \"fn\".")
    name := expect_ident(p)
    generics := parse_generic_params(p)

    f := FnDec{}
    f.signature = parse_params_dec(p)
    f.name = name.text
    f.generics = generics // after the signature: it replaces the whole struct
    f.span = {file_name=current_file, start=kw.span.start, end=current_token(p).span.end}
    return f
}

// ===========================================================================
// Top-level items
// ===========================================================================

// Top-level `name := expr`, `name: type = expr`, `name :: expr` or `name : type : expr`
parse_global_var_dec :: proc(p: ^Parser) -> ItemId {
    name := expect_ident(p)

    ty: Maybe(TypeSpecifier)
    is_const := false
    if accept_symbol(p, ":=") {
        // inferred variable
    } else if accept_symbol(p, "::") {
        is_const = true
    } else if accept_symbol(p, ":") {
        if accept_symbol(p, ":") { // `::` lexed as two tokens
            is_const = true
        } else {
            ty = parse_type(p)
            if accept_symbol(p, ":") { // `name : T : value`
                is_const = true
            } else {
                expect_symbol(p, "=")
            }
        }
    } else {
        fail_at(p, current_token(p).span,
            "Expected \":=\", \":\" or \"::\" after a top-level name (only declarations are allowed at the top level).")
    }

    if is_const && is_current_kw(p, .Struct) {
        fail_at(p, current_token(p).span,
            "`::` only declares constant values for now (use `struct Name {...}` for structs).")
    }
    if is_const && is_current_kw(p, .Enum) {
        fail_at(p, current_token(p).span,
            "`::` only declares constant values for now (use `enum Name {...}` for enums).")
    }

    value := parse_expr(p)
    end := end_stmt(p)

    item: Item
    if is_const {
        // OPUS-5.6: the type was read and then never used
        if t, typed := ty.?; typed do value = add_expr(Cast{to=t, target=value, coerce=true}, span_of(value))
        p.consts[name.text] = value // OPUS-5.5: visible to later top-level @if / @switch
        item = ConstDec{name=name.text, type=ty, value=value}
    } else {
        item = GlobalVarDec{name=name.text, type=ty, value=value}
    }
    return add_item(item, span_between(name.span, end))
}

parse_module_kw :: proc(p: ^Parser) -> ItemId {
    #partial switch current_token(p).kw {
    case .Alias:  return parse_type_alias(p)
    case .Struct: return parse_struct_dec(p)
    case .Union:  return parse_union_dec(p) // OPUS-5.5: was parse_tagged_union_dec
    case .Enum:   return parse_enum_dec(p)
    case .Fn:     return parse_fn_item(p, false)
    case .Export:
        consume_token(p)
        return parse_fn_item(p, true)
    case .Forward:
        s := consume_token(p)
        i := parse_import(p);
        return add_item(Forward{i}, s.span);
    case .Extern: return parse_extern_fn(p)
    case .Import: return parse_import(p)
    }
    fail_at(p, current_token(p).span, "Unexpected keyword at top level.")
}

// `alias Name = type`
parse_type_alias :: proc(p: ^Parser) -> ItemId {
    kw := consume_token(p)
    new_name := expect_ident(p)
    expect_symbol(p, "=")
    ty := parse_type(p)
    return add_item(TypeAlias{new_name.text, ty}, span_between(kw.span, end_stmt(p)))
}

// `struct Name { a, b: T }` or `struct Name::<$T, $G> { a: T, b: G }`
parse_struct_dec :: proc(p: ^Parser) -> ItemId {
    consume_token(p) // "struct"
    name := expect_ident(p)
    generics := parse_generic_params(p)
    fields, _ := parse_struct_body(p)
    // OPUS-5.5: no type takes 0 bytes (was an assertion in the resolver)
    if len(fields) == 0 do fail_at(p, name.span, "A struct needs at least one field.")
    return add_item(StructDec{name=name.text, generics=generics, fields=fields}, name.span)
}

// `enum Name { A, B }` or `enum Name: u8 { A, B = 5, C }`
parse_enum_dec :: proc(p: ^Parser) -> ItemId {
    consume_token(p) // "enum"
    name := expect_ident(p)
    backing, members, _ := parse_enum_body(p)
    return add_item(EnumDec{name=name.text, backing=backing, members=members}, name.span)
}

// OPUS-5.5: named functions accept `=> expr;` as well as a block.
// `fn ... { }` or `fn ... => expr;`; the optional `export` is already consumed
parse_fn_item :: proc(p: ^Parser, exported: bool) -> ItemId {
    f := parse_fn_signature(p)
    if is_fat_arrow(p) {
        f.block, _ = parse_arrow_body(p, f.signature)
        end_stmt(p)
    } else {
        f.block = parse_block(p)
    }
    f.export_name = exported
    return add_item(f, f.span)
}

// `extern fn name(..): T`
parse_extern_fn :: proc(p: ^Parser) -> ItemId {
    consume_token(p) // "extern"
    f := parse_fn_signature(p)
    end_stmt(p)
    return add_item(ExternFnDec{signature=f.signature, span=f.span}, f.span)
}

// `import "file.gala"` or `import { a, b } from "file.gala"`
parse_import :: proc(p: ^Parser) -> ItemId {
    importer := cur_file()
    kw := consume_token(p) // "import"

    symbols: [dynamic]string // nil for `import "file"`
    imports_all := true
    if is_symbol(current_token(p), "{") {
        consume_token(p)
        imports_all = false
        symbols = make([dynamic]string, context.allocator)
        for !is_symbol(current_token(p), "}") {
            append(&symbols, expect_ident(p).text)
            if !accept_symbol(p, ",") do break
        }
        expect_symbol(p, "}")
        if !is_current_kw(p, .From) {
            fail_at(p, current_token(p).span, "Expected keyword \"from\".")
        }
        consume_token(p) // "from"
    } else if current_token(p).kind != .String {
        fail_at(p, current_token(p).span, "Invalid token after \"import\".")
    }

    fname := consume_token(p)
    if fname.kind != .String do fail_at(p, fname.span, "Expected string.")
    end := end_stmt(p)

    resolved := handle_file(p.file, fname.text) // OPUS-5.5: keep the path, see below
    current_file = importer // handle_file switches to the imported file

    // OPUS-5.5: what this import brings in is visible to later top-level
    // @if / @switch / @link conditions (the module is fully resolved by now).
    if mid, loaded := get_ctx().modules[resolved]; loaded {
        decs := get_ctx().mods[mid].declarations
        if imports_all {
            for n, oid in decs.obj_exports do p.ct_scope.objects[n] = oid
            for n, tid in decs.ty_exports  do p.ct_scope.types[n] = tid
        } else {
            for n in symbols {
                if oid, ok := decs.obj_exports[n]; ok do p.ct_scope.objects[n] = oid
                if tid, ok := decs.ty_exports[n];  ok do p.ct_scope.types[n] = tid
            }
        }
    }

    return add_item(
        Import{fname=fname.text, symbols=symbols[:], imports_all=imports_all},
        span_between(kw.span, end),
    )
}

// ---- compile-time conditions ----------------------------------------------
// OPUS-5.5: the old WINDOWS / LINUX / POSIX-only condition parser is replaced by
// the compile-time evaluator in comptime.odin. Conditions are now ordinary
// expressions: constants, comparisons, @size_of(T) and so on.

// What a top-level condition can see: see Parser.consts and Parser.ct_scope.
ct_parse_env :: proc(p: ^Parser) -> CtEnv {
    return CtEnv{scope = &p.ct_scope, consts = &p.consts, parse_time = true}
}

// OPUS-5.5: condition of a top-level @if / else if, decided while the file is
// read. Once a branch is taken, later conditions are read but not evaluated
// (they may name things this platform doesn't have).
parse_toplevel_cond :: proc(p: ^Parser, evaluate: bool) -> bool {
    e := parse_condition(p)
    if !evaluate do return false
    v, err := ct_eval_bool(ct_parse_env(p), e)
    if err.msg != "" do fail_at(p, span_of(err.at), err.msg)
    return v
}

// Skips a `{ ... }` token-wise. The skipped code is never parsed, so
// imports in it aren't loaded and it may not even be valid on this platform.
skip_braced_block :: proc(p: ^Parser) {
    open := expect_symbol(p, "{")
    depth := 1
    for depth > 0 {
        t := consume_token(p)
        if t.kind == .EOF do fail_at(p, open.span, "Unterminated `{` in compile-time if.")
        if is_symbol(t, "{") {
            depth += 1
        } else if is_symbol(t, "}") {
            depth -= 1
        }
    }
}

// Parses the block if `cond` holds and no earlier branch was taken, skips it otherwise.
parse_comptime_branch :: proc(p: ^Parser, items: ^[dynamic]ItemId, cond: bool, taken: ^bool) {
    if cond && !taken^ {
        taken^ = true
        expect_symbol(p, "{")
        parse_item_list(p, items, true)
        expect_symbol(p, "}")
    } else {
        skip_braced_block(p)
    }
}

// `@if(cond) { items } else if (cond) { items } else { items }`
// The "@" is already consumed; the current token is `if`.
parse_comptime_if :: proc(p: ^Parser, items: ^[dynamic]ItemId) {
    consume_token(p) // "if"
    taken := false

    first := parse_toplevel_cond(p, true) // OPUS-5.5: any constant expression
    parse_comptime_branch(p, items, first, &taken)

    for is_current_kw(p, .Else) {
        consume_token(p)
        if is_current_kw(p, .If) {
            consume_token(p)
            c := parse_toplevel_cond(p, !taken) // OPUS-5.5: not evaluated after a taken branch
            parse_comptime_branch(p, items, c, &taken)
        } else {
            parse_comptime_branch(p, items, true, &taken)
            break
        }
    }
}

// `@link("./x.a")` / `@link("../x.a")` are relative to the file containing
// the directive. Anything else (absolute paths, bare names) goes to ld as is.
resolve_link_path :: proc(importer: string, path: string) -> string {
    if strings.has_prefix(path, "./") || strings.has_prefix(path, "../") {
        // ASTRA 6.2 FIX: keep explicit paths distinguishable from library names.
        resolved := resolve_import_path(importer, path)
        absolute, err := filepath.abs(resolved)
        if err == nil do return absolute
        return resolved
    }
    return path
}

// `@link("x.a")`, `@link(WINDOWS, "x.lib")`, `@link(POSIX, "a.a", "b.a")`.
// The "@" is already consumed; the current token is `link`.
parse_link_directive :: proc(p: ^Parser) {
    consume_token(p) // "link"
    expect_symbol(p, "(")
    active := true
    if current_token(p).kind != .String {
        // OPUS-5.5: the condition is any compile-time expression
        cond := parse_nested_expr(p)
        v, err := ct_eval_bool(ct_parse_env(p), cond)
        if err.msg != "" do fail_at(p, span_of(err.at), err.msg)
        active = v
        expect_symbol(p, ",")
    }
    for {
        if current_token(p).kind != .String {
            fail_at(p, current_token(p).span, "Expected a string for the @link path.")
        }
        s := consume_token(p)
        if active {
            append(&get_ctx().links, resolve_link_path(cur_file(), s.text))
        }
        if !accept_symbol(p, ",") do break
    }
    expect_symbol(p, ")")
}

// `@if ...`, `@switch ...`, `@assert(...)` or `@link ...` between declarations
parse_directive :: proc(p: ^Parser, items: ^[dynamic]ItemId) {
    at := consume_token(p) // "@"
    cur := current_token(p)
    if is_kw(cur, .If) {
        parse_comptime_if(p, items)
    } else if is_kw(cur, .Switch) { // OPUS-5.5: top-level @switch
        parse_comptime_switch_items(p, items)
    } else if cur.kind == .Ident && cur.text == "assert" { // OPUS-5.5: top-level @assert
        a := parse_assert_args(p)
        append(items, add_item(a, span_between(at.span, end_stmt(p))))
    } else if cur.kind == .Link {
        parse_link_directive(p)
    } else {
        // OPUS-5.5: list what is allowed
        fail_at(p, cur.span, "Expected @if, @switch, @assert or @link here.")
    }
}

// OPUS-5.5: `@switch value { case a, b: items; case: items }` between
// declarations. Decided while the file is read, like @if: only the chosen
// case is parsed, the others are skipped unread.
parse_comptime_switch_items :: proc(p: ^Parser, items: ^[dynamic]ItemId) {
    kw := consume_token(p) // "switch"
    env := ct_parse_env(p)
    subject := parse_condition(p)
    sv, err := ct_eval(env, subject)
    if err.msg != "" do fail_at(p, span_of(err.at), err.msg)
    expect_symbol(p, "{")

    taken := false
    default_at := -1
    seen := make(map[string]bool)
    for !is_symbol(current_token(p), "}") {
        if current_token(p).kind == .EOF do fail_at(p, kw.span, "Unterminated @switch.")
        if !is_current_kw(p, .Case) {
            fail_at(p, current_token(p).span, fmt.tprintf("Expected `case` or `}` in a @switch, found %s.", token_description(p)))
        }
        case_kw := consume_token(p)
        values := parse_case_values(p, false, &seen)
        expect_symbol(p, ":")

        if len(values) == 0 {
            if default_at >= 0 do fail_at(p, case_kw.span, "A @switch can only have one `case:`.")
            default_at = p.i
            skip_case_body(p)
            continue
        }
        hit := false
        if !taken {
            hit, err = ct_case_matches(env, sv, values)
            if err.msg != "" do fail_at(p, span_of(err.at), err.msg)
        }
        if hit {
            taken = true
            parse_case_items(p, items)
        } else {
            skip_case_body(p)
        }
    }
    // no case matched: go back and read the default
    if !taken && default_at >= 0 {
        end := p.i
        p.i = default_at
        parse_case_items(p, items)
        p.i = end
    }
    expect_symbol(p, "}")
}

// OPUS-5.5: declarations up to the next `case` or the closing `}`.
parse_case_items :: proc(p: ^Parser, items: ^[dynamic]ItemId) {
    for current_token(p).kind != .EOF && !is_symbol(current_token(p), "}") && !is_current_kw(p, .Case) {
        parse_list_entry(p, items, nil, true)
    }
}

// OPUS-5.5: skips a case body token-wise, up to the next `case` or `}` at its level.
skip_case_body :: proc(p: ^Parser) {
    depth := 0
    for {
        t := current_token(p)
        if t.kind == .EOF do return
        if depth == 0 && (is_symbol(t, "}") || is_kw(t, .Case)) do return
        if is_symbol(t, "{") do depth += 1
        if is_symbol(t, "}") do depth -= 1
        consume_token(p)
    }
}

// OPUS-5.5: `assert(cond)` or `assert(cond, "message")`; the "@" is already consumed.
parse_assert_args :: proc(p: ^Parser) -> ComptimeAssert {
    consume_token(p) // "assert"
    expect_symbol(p, "(")
    a := ComptimeAssert{cond = parse_nested_expr(p)}
    if accept_symbol(p, ",") {
        t := current_token(p)
        if t.kind != .String do fail_at(p, t.span, "The @assert message must be a string.")
        consume_token(p)
        a.message = t.text
    }
    expect_symbol(p, ")")
    return a
}

// OPUS-5.5: `@if`, `@switch` or `@assert` inside a function body. Every branch
// is parsed here; the resolver decides which one counts (see ComptimeIf).
parse_comptime_stmt :: proc(p: ^Parser) -> StmtId {
    at := consume_token(p) // "@"
    t := current_token(p)
    switch {
    case is_kw(t, .If):     return parse_comptime_if_stmt(p)
    case is_kw(t, .Switch): return parse_comptime_switch_stmt(p)
    case is_kw(t, .For):    return parse_comptime_for_stmt(p)
    case t.kind == .Ident && t.text == "assert":
        a := parse_assert_args(p)
        return add_stmt(a, span_between(at.span, end_stmt(p)))
    case t.kind == .Link:
        fail_at(p, t.span, "@link only works between declarations, not inside a function.")
    }
    fail_at(p, t.span, "Expected @if, @switch or @assert here.")
}

// OPUS-5.5: `@if cond { } else if cond { } else { }` inside a function.
parse_comptime_if_stmt :: proc(p: ^Parser) -> StmtId {
    kw := consume_token(p) // "if"
    branches := new_list(ComptimeBranch)
    cond := parse_condition(p)
    append(&branches, ComptimeBranch{cond = cond, block = parse_block(p)})
    for is_current_kw(p, .Else) {
        consume_token(p)
        if is_current_kw(p, .If) {
            consume_token(p)
            c := parse_condition(p)
            append(&branches, ComptimeBranch{cond = c, block = parse_block(p)})
        } else {
            append(&branches, ComptimeBranch{block = parse_block(p)})
            break
        }
    }
    return add_stmt(ComptimeIf{branches = branches[:], chosen = -1}, kw.span)
}


// MEEEE!!! I DID THISSSS!!! IT'S STUILL MY LANGUAGE!!!! AAAAAAAAAAAHAHAHHAHAHHH
parse_comptime_for_stmt :: proc(p: ^Parser) -> StmtId {
    tok := consume_token(p) // "for"

    // copy-paste from normal for. it's essentialy the same.
    names: [dynamic]struct{ name: string, span: Span, oid: ObjId}
    d := expect_ident(p) // base one
    append(&names, {d.text, d.span, 0})
    for is_symbol(current_token(p), ",") {
        consume_token(p) // ","
        i := expect_ident(p)
        append(&names, {i.text, i.span, 0})
    }

    if !is_current_kw(p, .In) {
        fail_at(p, current_token(p).span, "Expected \"in\".")
    }
    consume_token(p) // "in"

    expr := parse_condition(p)
    block := parse_block(p)
    return add_stmt(ComptimeForLoop{names = names[:], expr = expr, block = block}, tok.span)
}

// OPUS-5.5: `@switch value { case a, b: ...; case: ... }` inside a function.
parse_comptime_switch_stmt :: proc(p: ^Parser) -> StmtId {
    kw := consume_token(p) // "switch"
    subject := parse_condition(p)
    expect_symbol(p, "{")
    prev_ignore := p.ignore_struct_lit
    p.ignore_struct_lit = false
    defer p.ignore_struct_lit = prev_ignore

    branches := new_list(ComptimeBranch)
    seen := make(map[string]bool)
    has_default := false
    for accept_symbol(p, ";") {}
    for !is_symbol(current_token(p), "}") {
        if current_token(p).kind == .EOF do fail_at(p, kw.span, "Unterminated @switch.")
        if !is_current_kw(p, .Case) {
            fail_at(p, current_token(p).span, fmt.tprintf("Expected `case` or `}` in a @switch, found %s.", token_description(p)))
        }
        case_kw := consume_token(p)
        values := parse_case_values(p, false, &seen)
        expect_symbol(p, ":")
        if len(values) == 0 {
            if has_default do fail_at(p, case_kw.span, "A @switch can only have one `case:`.")
            has_default = true
        }
        stmts := new_list(StmtId)
        parse_case_stmts(p, &stmts)
        append(&branches, ComptimeBranch{values = values, block = Block{stmts = stmts[:]}})
    }
    expect_symbol(p, "}")
    return add_stmt(ComptimeIf{subject = subject, branches = branches[:], chosen = -1}, kw.span)
}

// OPUS-5.5: `@type_id(T)`, `@size_of(T)` and `@type_info(T)` in an expression.
// OPUS-5.5: @type_id and @size_of are the only spellings (the plain keywords were
// removed). They work in ordinary code and wherever a compile-time value is
// needed. @type_info(T) is type_info(@type_id(T))^.
// ASTRA-6.2 Parse @slice(pointer, count) and diagnose unknown intrinsics.
parse_comptime_expr :: proc(p: ^Parser) -> ExprId {
    at := consume_token(p) // "@"
    t := current_token(p)
    switch {
    case t.kind == .Ident && t.text == "slice":
        consume_token(p)
        expect_symbol(p, "(")
        pointer := parse_expr(p)
        expect_symbol(p, ",")
        count := parse_expr(p)
        close := expect_symbol(p, ")")
        return add_expr(SliceFrom{pointer, count}, span_between(at.span, close.span))
    case t.kind == .Ident && t.text == "type_id": // OPUS-5.5: no longer a keyword token
        consume_token(p)
        expect_symbol(p, "(")
        node := TypeIdOf{}
        node.t, node.expr = parse_type_or_expr(p)
        close := expect_symbol(p, ")")
        return add_expr(node, span_between(at.span, close.span))
    case t.kind == .Ident && t.text == "size_of": // OPUS-5.5: no longer a keyword token
        consume_token(p)
        expect_symbol(p, "(")
        ty, ex := parse_type_or_expr(p)
        close := expect_symbol(p, ")")
        return add_expr(SizeOf{t = ty, expr = ex}, span_between(at.span, close.span))
    case t.kind == .TypeInfoOf:
        consume_token(p)
        expect_symbol(p, "(")
        node := TypeIdOf{}
        node.t, node.expr = parse_type_or_expr(p)
        close := expect_symbol(p, ")")
        span := span_between(at.span, close.span)
        // the TypeInfo value, not the pointer type_info returns, so
        // `@type_info(T).name` works at run time as well as at compile time
        info := add_expr(TypeInfoOf{add_expr(node, span)}, span)
        return add_expr(Deref{info}, span)
    }
    fail_at(p, t.span, "Expected @slice, @type_id, @size_of or @type_info here.")
}

// ASTRA-6.2 Restart at a semicolon or line boundary outside a braced body.
// Leave an enclosing brace for its owner. Always skip at least the failed
// entry's first token, even when its parser rejected it without advancing.
sync_after_error :: proc(p: ^Parser, start: int, nested: bool) {
    failed := p.i
    depth := 0
    p.i = start
    for current_token(p).kind != .EOF {
        t := current_token(p)
        if depth == 0 {
            if nested && is_symbol(t, "}") do return
            if p.i > start && p.i >= failed && t.nl_before do return
            if is_symbol(t, ";") && p.i >= failed {
                consume_token(p)
                return
            }
        }
        consume_token(p)
        if is_symbol(t, "{") do depth += 1
        if is_symbol(t, "}") && depth > 0 {
            depth -= 1
            if depth == 0 && p.i >= failed do return
        }
    }
}

// ASTRA-6.2 Each active entry owns its checkpoint. Restore parser mode
// explicitly because aborting a rule bypasses that rule's deferred cleanup.
parse_list_entry :: proc(p: ^Parser, items: ^[dynamic]ItemId, stmts: ^[dynamic]StmtId, nested: bool, scope := -1) {
    // ASTRA-6.2 Replay only complete entries. Keep original tokens and positions intact.
    entry_start := p.i
    if lsp_checking {
        for e in lsp_omitted {
            if e.file_name == p.file && e.start == current_token(p).span.start && e.end > e.start {
                for current_token(p).kind != .EOF && current_token(p).span.start < e.end do consume_token(p)
                return
            }
        }
    }
    previous_parser, previous_start, previous_nested := lsp_active_parser, lsp_active_start, lsp_active_nested
    if lsp_checking {
        lsp_active_parser, lsp_active_start, lsp_active_nested = p, entry_start, nested
    }
    defer {
        if lsp_checking {
            lsp_active_parser, lsp_active_start, lsp_active_nested = previous_parser, previous_start, previous_nested
            if p.i > entry_start do append(&lsp_entries, Span{p.file, p.tokens[entry_start].span.start, p.tokens[p.i-1].span.end})
        }
    }
    // ASTRA-6.2 Attribute nested statements to their own entry and restore the enclosing one.
    record := LspStatement{scope = scope}
    enclosing := lsp_recording
    if lsp_checking {
        lsp_recording = &record if stmts != nil else nil
    }
    defer lsp_recording = enclosing
    checkpoint: libc.jmp_buf = ---
    outer := p.recovery
    p.recovery = &checkpoint
    defer p.recovery = outer
    start := p.i
    ignore := p.ignore_struct_lit
    if libc.setjmp(&checkpoint) != 0 {
        p.ignore_struct_lit = ignore
        sync_after_error(p, start, nested)
        return
    }
    if stmts != nil {
        stmt := parse_stmt(p, stmts)
        // ASTRA-6.2 Only completed statements have a boundary safe for a recovery pass to omit.
        if lsp_checking {
            record.span = Span{p.file, p.tokens[entry_start].span.start, p.tokens[p.i-1].span.end}
            append(&lsp_statements, record)
        }
        append(stmts, stmt)
        return
    }
    tok := current_token(p)
    switch {
    case tok.kind == .Keyword:
        append(items, parse_module_kw(p))
    case tok.kind == .Ident:
        // ASTRA-6.2 Top-level variable and constant initialisers share the file scope.
        if lsp_checking do lsp_recording = &record
        append(items, parse_global_var_dec(p))
        if lsp_checking {
            append(&record.binds, tok.text)
            record.span = Span{p.file, tok.span.start, p.tokens[p.i-1].span.end}
            append(&lsp_statements, record)
        }
    case is_symbol(tok, "@"):
        parse_directive(p, items)
    case is_symbol(tok, ";"):
        consume_token(p) // stray `;`
    case:
        fail_at(p, tok.span, "Expected a declaration, import or directive.")
    }
}

// Parses items until EOF, or (nested) until the `}` closing a compile-time block.
parse_item_list :: proc(p: ^Parser, items: ^[dynamic]ItemId, nested: bool) {
    for current_token(p).kind != .EOF {
        tok := current_token(p)
        if nested && is_symbol(tok, "}") do return

        // ASTRA-6.2 Catch errors from one top-level or conditional declaration.
        parse_list_entry(p, items, nil, nested)
    }
    if nested {
        fail_at(p, prev_token_span(p), "Expected \"}\" to close the compile-time block.")
    }
}

parse_tokens :: proc(file_name: string, tokens: []Token) -> AST {
    // set the global for the duration of this parse; nested imports restore it
    prev_file := current_file
    current_file = file_name
    defer current_file = prev_file

    p := Parser{file=file_name, tokens=tokens}
    p.consts = make(map[string]ExprId)        // OPUS-5.5: for top-level @if / @switch
    p.ct_scope = new_scope(&get_ctx().base_mod) // OPUS-5.5: imported names, see parse_import
    items := new_list(ItemId)
    parse_item_list(&p, &items, false)
    return AST{items=items}
}

// OPUS-5.5: two kinds of named union, told apart by the word after the name.
//
//   union Raw { whole: u32, bits: f32 }          C union: the fields share memory,
//                                                no tag, the caller tracks which
//                                                field holds a value. Its own
//                                                type, like a named struct.
//                                                (`alias R = union { ... }` names
//                                                an anonymous one instead.)
//   union Event tagged { reading: Reading, ... } tagged union: remembers which
//                                                variant it holds.
//
// `tagged` is only special in this position; it is still a valid name elsewhere.
parse_union_dec :: proc(p: ^Parser) -> ItemId {
    kw := consume_token(p) // "union"
    name := expect_ident(p)
    if turbofish_ahead(p) != 0 {
        fail_at(p, name.span, "Unions can't be generic yet.") // OPUS-5.5
    }
    tagged := current_token(p).kind == .Ident && current_token(p).text == "tagged"
    if tagged do consume_token(p)
    if !is_symbol(current_token(p), "{") {
        fail_at(p, current_token(p).span,
            fmt.tprintf("Expected \"{{\" or \"tagged {{\" after `union %s`, found %s.", name.text, token_description(p)))
    }
    if !tagged {
        fields, _ := parse_struct_body(p)
        if len(fields) == 0 do fail_at(p, name.span, "A union needs at least one field.")
        // was a TypeAlias of an anonymous union; now nominal, like a named struct
        return add_item(StructDec{name=name.text, fields=fields, is_union=true}, name.span)
    }
    return parse_tagged_union_body(p, kw, name)
}

// OPUS-5.5: was parse_tagged_union_dec; `union Name tagged` is already consumed.
// A tagged union is nominal. Reuse StructDec so forward declarations, imports
// and layout keep working: struct { $discriminant: enum, $payload: union }.
parse_tagged_union_body :: proc(p: ^Parser, kw, name: Token) -> ItemId {
    variants, close := parse_struct_body(p)
    span := span_between(kw.span, close.span)
    if len(variants) == 0 do fail_at(p, span, "A tagged union needs at least one variant.")
    members := make([]EnumMember, len(variants))
    for v, i in variants {
        if ts_is_generic(v.t) do fail_at(p, v.span, "Expected a concrete variant type.")
        members[i] = EnumMember{name=v.name, span=v.span}
    }
    fields := make([]StructField, 2)
    fields[0] = StructField{name=TAGGED_DISCRIMINANT, t=EnumSpecifier{members=members, span=span}, span=span} // OPUS-5.5: was "$discriminant"
    fields[1] = StructField{name=TAGGED_STORAGE, t=UnionSpecifier{fields=variants, span=span}, span=span}
    return add_item(StructDec{name=name.text, fields=fields}, name.span)
}

// Arity is part of the private field name. A two-place unpack cannot
// accidentally consume the first two elements of a three-result call.
result_slot :: proc(count, index: int) -> string {
    return fmt.aprintf("$result%d_%d", count, index)
}

// ASTRSA<GPT-6>: Parse fn f(): T, U while retaining grouped results for
// compatibility and nested function types. parse_type consumes internal commas.
parse_result_type :: proc(p: ^Parser, allow_bare_results: bool) -> TypeSpecifier {
    start := current_token(p).span
    grouped := accept_symbol(p, "(")
    first := parse_type(p)
    if !grouped && (!allow_bare_results || !is_symbol(current_token(p), ",")) {
        return first
    }

    fields := new_list(StructField)
    append(&fields, StructField{t=first, span=type_specifier_span(first)})
    for accept_symbol(p, ",") {
        t := parse_type(p)
        append(&fields, StructField{t=t, span=type_specifier_span(t)})
    }
    if grouped do expect_symbol(p, ")")
    if len(fields) < 2 do fail_at(p, start, "Expected at least two result types.")
    for &field, i in fields do field.name = result_slot(len(fields), i)
    return StructSpecifier{fields=fields[:], span=span_between(start, prev_token_span(p))}
}

parse_value_tail :: proc(p: ^Parser, first: ExprId) -> []ExprId {
    values := new_list(ExprId)
    append(&values, first)
    for accept_symbol(p, ",") do append(&values, parse_expr(p))
    return values[:]
}

// Expand before resolution so generic cloning and scope checking see ordinary
// statements. All destinations and RHS expressions are evaluated exactly once.
parse_parallel :: proc(p: ^Parser, prefix: ^[dynamic]StmtId, first: ExprId) -> StmtId {
    lhs := new_list(ExprId)
    append(&lhs, first)
    for accept_symbol(p, ",") do append(&lhs, parse_assignment_target(p))
    declare := accept_symbol(p, ":=")
    if !declare do expect_symbol(p, "=")
    initial := parse_expr(p)
    rhs := parse_value_tail(p, initial)
    span := span_between(span_of(first), end_stmt(p))
    // OPUS-5.5: `a, ok := u.name` asks a tagged union for (value, ok) instead of
    // the single value that panics on the wrong variant. The checker decides
    // whether `u` really is a tagged union.
    if len(lhs) == 2 && len(rhs) == 1 {
        if fa, is_field := get_expr(rhs[0]).(FieldAccess); is_field && fa.unpack_count == 0 {
            fa.variant_read = .With_Ok
            get_ctx().exprs[rhs[0]] = fa
        }
    }
    if len(rhs) != 1 && len(rhs) != len(lhs) {
        fail_at(p, span, "Different numbers of targets and values.")
    }

    targets := make([]ExprId, len(lhs))
    names := make([]string, len(lhs))
    for dst, i in lhs {
        at := span_of(dst)
        sym, ident := get_expr(dst).(Symbol)
        if ident && sym.name == "_" do continue
        if declare {
            if !ident do fail_at(p, at, "A declaration needs names on the left.")
            names[i] = sym.name
        } else {
            name := fmt.aprintf("$dest%d_%d", span.start, i)
            address := add_expr(Reference{dst}, at)
            append(prefix, add_stmt(VarDec{name=name, value=address, assign_target=true}, at))
            targets[i] = add_expr(Deref{add_expr(Symbol{name}, at)}, at)
            names[i] = name
        }
    }

    temps := make([]string, len(rhs))
    for value, i in rhs {
        name := fmt.aprintf("$saved%d_%d", span.start, i)
        temp := VarDec{name=name, value=value}
        if len(rhs) > 1 && !declare && names[i] != "" {
            temp.destination = add_expr(Symbol{names[i]}, span_of(lhs[i]))
        }
        temps[i] = name
        append(prefix, add_stmt(temp, span_of(value)))
    }
    last: StmtId
    for dst, i in lhs {
        at := span_of(dst)
        source := temps[0]
        if len(rhs) > 1 do source = temps[i]
        value := add_expr(Symbol{source}, at)
        if len(rhs) == 1 {
            value = add_expr(FieldAccess{target=value, field=result_slot(len(lhs), i), unpack_count=len(lhs)}, at)
        }
        if names[i] == "" {
            // Still check the result count, even for an all-discard unpack.
            last = add_stmt(VarDec{name=fmt.aprintf("$discard%d_%d", span.start, i), value=value}, at)
        } else if declare {
            last = add_stmt(VarDec{name=names[i], value=value}, at)
        } else {
            last = add_stmt(Assignment{target=targets[i], value=value}, at)
        }
        if i+1 < len(lhs) do append(prefix, last)
    }
    return last
}

