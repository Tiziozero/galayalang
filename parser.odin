package main

import "core:path/filepath"

import "core:strings"
import "core:fmt"

Parser :: struct {
    file:   string,
    tokens: []Token,
    i:      int,

    ignore_struct_lit: bool,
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

// Highlight `span` and abort.
fail_at :: proc(span: Span, msg: string) -> ! {
    highlight_lines(cur_file(), span)
    gala_panic(msg)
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
    id := new_expr(e)
    set_expr_span(id, span)
    return id
}

add_stmt :: proc(s: Stmt, span: Span) -> StmtId {
    copy := span
    if copy.file_name == "" do copy.file_name = cur_file()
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

expect_symbol :: proc(p: ^Parser, str: string, loc:=#caller_location) -> Token {
    c := current_token(p)
    if c.kind != .Symbol {
        highlight_lines(cur_file(), c.span, loc)
        gala_panicf("Expected symbol \"{}\", got: {}", str, c)
    }
    if c.text != str {
        highlight_lines(cur_file(), c.span, loc)
        gala_panic("Expected", str, "got:", c.text)
    }
    return consume_token(p)
}

expect_ident :: proc(p: ^Parser) -> Token {
    c := current_token(p)
    if c.kind != .Ident {
        highlight_lines(cur_file(), c.span)
        gala_panic("Expected ident got:", c)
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

// Struct literals, array literals and strings are only allowed here, at the
// start of an expression (so `a == Foo{}` and `"abc"[0]` don't parse).
parse_expr :: proc(p: ^Parser) -> ExprId {
    cur := current_token(p)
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
        fail_at(cur.span, "`{}` zero-initialiser isn't implemented yet.")
    case cur.kind == .String:
        s := consume_token(p)
        return add_expr(String{s=s.text}, s.span)
    }
    return parse_binop(p, 0)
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
            if len(positional) > 0 do fail_at(cur.span, MIXED_FIELDS_MSG)
            fname := expect_ident(p)
            consume_token(p) // "="
            expr := parse_nested_expr(p)
            if fname.text in fields do fail_at(fname.span, "duplicate fields.")
            fields[fname.text] = {expr, fname.span}
        } else {
            if len(fields) > 0 do fail_at(cur.span, MIXED_FIELDS_MSG)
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
parse_array_lit :: proc(p: ^Parser) -> ExprId {
    open_b := consume_token(p) // "["
    size, size_expr := parse_array_size(p)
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

    // with a constant-expression size the resolver does this check
    if size_expr == nil && len(elems) > size {
        fail_at(span, "too many elements in array initialiser")
    }

    init: []ExprId // nil for `{}`
    if len(elems) > 0 do init = elems[:]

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
        if !ok do fail_at(n.span, "Invalid array size.")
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
        e = Cast{ty, target}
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
    case .Ident:
        consume_token(p)
        return add_expr(Symbol{tok.text}, tok.span)
    case .Number:
        consume_token(p)
        return add_expr(Number{tok.text}, tok.span)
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
    case .TypeIdOf:
        consume_token(p)
        expect_symbol(p, "(")
        node := TypeIdOf{}
        node.t, node.expr = parse_type_or_expr(p)
        close := expect_symbol(p, ")")
        return add_expr(node, span_between(tok.span, close.span))
    case .SizeOf:
        consume_token(p)
        expect_symbol(p, "(")
        t, ex := parse_type_or_expr(p)
        close := expect_symbol(p, ")")
        return add_expr(SizeOf{t=t, expr=ex}, span_between(tok.span, close.span))
    }
    fail_at(tok.span, "invalid primary token")
}

// `.RED`: an enum member, the enum type comes from the expected type.
// A leading `.` can only start this: `a.b` is handled in parse_postfix, where
// the `.` follows a primary.
parse_implicit_selector :: proc(p: ^Parser) -> ExprId {
    dot := consume_token(p) // "."
    if current_token(p).kind != .Ident {
        fail_at(current_token(p).span, "Expected an enum member name after `.`.")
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
            fail_at(current_token(p).span, "Positional arguments can't come after named arguments.")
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
        consume_fat_arrow(p)
        e := parse_expr(p)
        end_pos = span_of(e).end

        ret_id := add_stmt(Return{expr=e}, span_of(e))
        stmts := new_list(StmtId)
        append(&stmts, ret_id)
        lit.block = Block{stmts=stmts[:]}
    } else if is_symbol(current_token(p), "{") {
        lit.block = parse_block(p)
        end_pos = prev_token_span(p).end // the closing "}"
    } else {
        fail_at(current_token(p).span, "Expected '{' or '=>' after function literal signature.")
    }

    lit.span = {start=kw.span.start, end=end_pos}
    return add_expr(lit, lit.span)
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
starts_type_only :: proc(p: ^Parser) -> bool {
    t := current_token(p)
    return is_symbol(t, "^") || is_symbol(t, "[") || is_symbol(t, "$") ||
           is_kw(t, .Fn) || is_kw(t, .Enum) || t.kind == .Any
}

// `Box::<i32>`, `Pair::<[]i64, $T>`: `Name::<..>` that is not followed by a
// call or a struct literal can only be a type.
type_args_ahead :: proc(p: ^Parser) -> bool {
    e := generic_args_end(p)
    if e < 0 do return false
    after := peek_token(p, e)
    return !is_symbol(after, "(") && !is_symbol(after, "{")
}

// Argument of `size_of(..)` / `type_id(..)`: a type, or an expression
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
    if len(list) == 0 do fail_at(close.span, "Expected at least one type argument.")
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
    if len(list) == 0 do fail_at(current_token(p).span, "Expected at least one type parameter name.")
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

parse_type :: proc(p: ^Parser) -> TypeSpecifier {
    tok := current_token(p)

    switch {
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
        fields, close := parse_struct_body(p)
        return UnionSpecifier{fields=fields, span=span_between(tok.span, close.span)}

    case is_kw(tok, .Enum):
        consume_token(p)
        backing, members, close := parse_enum_body(p)
        return EnumSpecifier{backing=backing, members=members, span=span_between(tok.span, close.span)}

    case tok.kind == .Any:
        consume_token(p)
        return AnySpecifier{span=tok.span}
    }
    fail_at(tok.span, "Invalid token in type specifier.")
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
        fail_at(current_token(p).span, "Expected at least one generic argument.")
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
            if m.name == n.text do fail_at(n.span, "Duplicate enum member.")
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
        fail_at(span_between(open.span, close.span), "An enum needs at least one member.")
    }
    return backing, out[:], close
}

// ===========================================================================
// Statements
// ===========================================================================

parse_block :: proc(p: ^Parser) -> Block {
    expect_symbol(p, "{")
    prev := p.ignore_struct_lit
    p.ignore_struct_lit = false
    stmts := new_list(StmtId)
    for !is_symbol(current_token(p), "}") && current_token(p).kind != .EOF {
        if accept_symbol(p, ";") do continue // stray `;`
        last := parse_stmt(p, &stmts)
        append(&stmts, last)
    }
    expect_symbol(p, "}")
    p.ignore_struct_lit = prev
    return Block{stmts=stmts[:]}
}

parse_stmt :: proc(p: ^Parser, prefix: ^[dynamic]StmtId) -> StmtId {
    tok := current_token(p)
    next := next_token(p)

    switch {
    // `f::<T>(..)` may be lexed as `f` `:` `:` `<`, so rule that out for `:`
    case tok.kind == .Ident && (is_symbol(next, ":=") ||
            (is_symbol(next, ":") && turbofish_at(p, 1) == 0)):
        return parse_var_dec(p)
    case is_kw(tok, .Return):   return parse_return(p)
    case is_kw(tok, .If):       return parse_if(p)
    case is_kw(tok, .While):    return parse_while(p)
    case is_kw(tok, .For):      return parse_for(p)
    case is_kw(tok, .Break), is_kw(tok, .Continue):
        return parse_loop_jump(p)
    }
    return parse_expr_stmt(p, prefix)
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

parse_return :: proc(p: ^Parser) -> StmtId {
    kw := consume_token(p)
    // a bare `return` is followed by `;` or the end of the block
    if is_symbol(current_token(p), ";") || is_symbol(current_token(p), "}") {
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
    s.base_block = parse_block(p)

    alts := new_list(AltCon)
    for is_current_kw(p, .Else) && is_kw(next_token(p), .If) {
        consume_token(p) // else
        consume_token(p) // if
        cond := parse_condition(p)
        append(&alts, AltCon{cond, parse_block(p)})
    }
    s.alt = alts[:]

    if is_current_kw(p, .Else) {
        consume_token(p)
        s.else_block = parse_block(p)
        s.has_else_block = true
    }
    return add_stmt(s, tok.span)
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
        fail_at(current_token(p).span, "Expected \"in\".")
    }
    consume_token(p) // "in"

    expr := parse_condition(p)
    block := parse_block(p)
    return add_stmt(ForLoop{names = names[:], expr = expr, block = block}, tok.span)
}

parse_loop_jump :: proc(p: ^Parser) -> StmtId {
    tok := consume_token(p) // "break" / "continue"
    span := span_between(tok.span, end_stmt(p))
    if tok.kw == .Break {
        return add_stmt(BreakStmt{}, span)
    }
    return add_stmt(ContinueStmt{}, span)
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
            fail_at(start, "A discard is only valid as an assignment target.")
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
            if grouped do fail_at(current_token(p).span, GROUPED_DEFAULT_MSG)
            consume_token(p)
            inferred = true
            ty = BaseType{ident="", span=name.span} // placeholder
            default = parse_nested_expr(p)
        } else {
            expect_symbol(p, ":")
            if is_symbol(current_token(p), ".") && is_symbol(next_token(p), ".") {
                if grouped do fail_at(name.span, "A variadic parameter can't be part of a grouped declaration.")
                consume_token(p)
                consume_token(p)
                f.is_variadic = true
                f.variadic_ty = parse_type(p)
                f.variadic_param_name = name.text
                f.variadic_param_span = name.span
                if seen_variadic {
                    fail_at(name.span, "Only one variadic parameter is allowed.")
                }

                if seen_default {
                    fail_at(name.span, "A variadic parameter must come before parameters with default values.")
                }

                seen_variadic = true
                if !accept_symbol(p, ",") do break
                continue
            }
            ty = parse_type(p)

            if is_symbol(current_token(p), "=") {
                if grouped do fail_at(current_token(p).span, GROUPED_DEFAULT_MSG)
                consume_token(p)
                if _, is_any := ty.(AnySpecifier); is_any {
                    fail_at(name.span, "Default values aren't supported for `any` parameters.")
                }
                default = parse_nested_expr(p)
            }
        }

        if default != nil {
            seen_default = true
        } else if seen_default {
            fail_at(names[0].span, "A parameter without a default value can't come after one with a default.")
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
    if !is_kw(kw, .Fn) do fail_at(kw.span, "Expected \"fn\".")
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
        fail_at(current_token(p).span,
            "Expected \":=\", \":\" or \"::\" after a top-level name (only declarations are allowed at the top level).")
    }

    if is_const && is_current_kw(p, .Struct) {
        fail_at(current_token(p).span,
            "`::` only declares constant values for now (use `struct Name {...}` for structs).")
    }
    if is_const && is_current_kw(p, .Enum) {
        fail_at(current_token(p).span,
            "`::` only declares constant values for now (use `enum Name {...}` for enums).")
    }

    value := parse_expr(p)
    end := end_stmt(p)

    item: Item
    if is_const {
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
    case .Union:  return parse_tagged_union_dec(p)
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
    fail_at(current_token(p).span, "Unexpected keyword at top level.")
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
    return add_item(StructDec{name=name.text, generics=generics, fields=fields}, name.span)
}

// `enum Name { A, B }` or `enum Name: u8 { A, B = 5, C }`
parse_enum_dec :: proc(p: ^Parser) -> ItemId {
    consume_token(p) // "enum"
    name := expect_ident(p)
    backing, members, _ := parse_enum_body(p)
    return add_item(EnumDec{name=name.text, backing=backing, members=members}, name.span)
}

// `fn ... { }`; the optional `export` is already consumed
parse_fn_item :: proc(p: ^Parser, exported: bool) -> ItemId {
    f := parse_fn_signature(p)
    f.block = parse_block(p)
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
            fail_at(current_token(p).span, "Expected keyword \"from\".")
        }
        consume_token(p) // "from"
    } else if current_token(p).kind != .String {
        fail_at(current_token(p).span, "Invalid token after \"import\".")
    }

    fname := consume_token(p)
    if fname.kind != .String do fail_at(fname.span, "Expected string.")
    end := end_stmt(p)

    handle_file(p.file, fname.text)
    current_file = importer // handle_file switches to the imported file

    return add_item(
        Import{fname=fname.text, symbols=symbols[:], imports_all=imports_all},
        span_between(kw.span, end),
    )
}

// ---- compile-time conditions ----------------------------------------------
// cond := or ; or := and ("||" and)* ; and := not ("&&" not)*
// not  := "!" not | "(" cond ")" | WINDOWS | POSIX
//
// ASTRA 6.2 FIX: evaluate conditions against the compilation target.

comptime_name :: proc(t: Token) -> bool {
    switch t.text {
    case "WINDOWS": return compilation_target_os == .Windows
    case "POSIX":   return compilation_target_os != .Windows
    case "LINUX":   return compilation_target_os == .Linux
    }
    highlight_lines(cur_file(), t.span)
    gala_panic("Unknown compile-time condition:", t.text, "(expected WINDOWS, LINUX or POSIX)")
}

parse_comptime_not :: proc(p: ^Parser) -> bool {
    if accept_symbol(p, "!") {
        return !parse_comptime_not(p)
    }
    if accept_symbol(p, "(") {
        v := parse_comptime_cond(p)
        expect_symbol(p, ")")
        return v
    }
    return comptime_name(expect_ident(p))
}

parse_comptime_and :: proc(p: ^Parser) -> bool {
    v := parse_comptime_not(p)
    for accept_symbol(p, "&&") {
        r := parse_comptime_not(p) // no short circuit: always consume the tokens
        v = v && r
    }
    return v
}

parse_comptime_cond :: proc(p: ^Parser) -> bool {
    v := parse_comptime_and(p)
    for accept_symbol(p, "||") {
        r := parse_comptime_and(p)
        v = v || r
    }
    return v
}

// `(cond)`
parse_comptime_paren_cond :: proc(p: ^Parser) -> bool {
    expect_symbol(p, "(")
    cond := parse_comptime_cond(p)
    expect_symbol(p, ")")
    return cond
}

// Skips a `{ ... }` token-wise. The skipped code is never parsed, so
// imports in it aren't loaded and it may not even be valid on this platform.
skip_braced_block :: proc(p: ^Parser) {
    open := expect_symbol(p, "{")
    depth := 1
    for depth > 0 {
        t := consume_token(p)
        if t.kind == .EOF do fail_at(open.span, "Unterminated `{` in compile-time if.")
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

    first := parse_comptime_paren_cond(p)
    parse_comptime_branch(p, items, first, &taken)

    for is_current_kw(p, .Else) {
        consume_token(p)
        if is_current_kw(p, .If) {
            consume_token(p)
            c := parse_comptime_paren_cond(p)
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
        active = parse_comptime_cond(p)
        expect_symbol(p, ",")
    }
    for {
        if current_token(p).kind != .String {
            fail_at(current_token(p).span, "Expected a string for the @link path.")
        }
        s := consume_token(p)
        if active {
            append(&get_ctx().links, resolve_link_path(cur_file(), s.text))
        }
        if !accept_symbol(p, ",") do break
    }
    expect_symbol(p, ")")
}

// `@if ...` or `@link ...`
parse_directive :: proc(p: ^Parser, items: ^[dynamic]ItemId) {
    consume_token(p) // "@"
    cur := current_token(p)
    if is_kw(cur, .If) {
        parse_comptime_if(p, items)
    } else if cur.kind == .Link {
        parse_link_directive(p)
    } else {
        fail_at(cur.span, "Unexpected token. want compiler directive")
    }
}

// Parses items until EOF, or (nested) until the `}` closing a compile-time block.
parse_item_list :: proc(p: ^Parser, items: ^[dynamic]ItemId, nested: bool) {
    for current_token(p).kind != .EOF {
        tok := current_token(p)
        if nested && is_symbol(tok, "}") do return

        switch {
        case tok.kind == .Keyword:
            append(items, parse_module_kw(p))
        case tok.kind == .Ident:
            append(items, parse_global_var_dec(p))
        case is_symbol(tok, "@"):
            parse_directive(p, items)
        case is_symbol(tok, ";"):
            consume_token(p) // stray `;`
        case:
            fail_at(tok.span, "Expected a declaration, import or directive.")
        }
    }
    if nested {
        fail_at(prev_token_span(p), "Expected \"}\" to close the compile-time block.")
    }
}

parse_tokens :: proc(file_name: string, tokens: []Token) -> AST {
    // set the global for the duration of this parse; nested imports restore it
    prev_file := current_file
    current_file = file_name
    defer current_file = prev_file

    p := Parser{file=file_name, tokens=tokens}
    items := new_list(ItemId)
    parse_item_list(&p, &items, false)
    return AST{items=items}
}

// A named union is nominal. Anonymous 'union {...}' remains raw storage.
// Reuse StructDec so forward declarations, imports and layout keep working.
parse_tagged_union_dec :: proc(p: ^Parser) -> ItemId {
    kw := consume_token(p)
    name := expect_ident(p)
    if turbofish_ahead(p) != 0 {
        fail_at(name.span, "Generic tagged unions are not supported yet.")
    }
    variants, close := parse_struct_body(p)
    span := span_between(kw.span, close.span)
    if len(variants) == 0 do fail_at(span, "A tagged union needs at least one variant.")
    members := make([]EnumMember, len(variants))
    for v, i in variants {
        if ts_is_generic(v.t) do fail_at(v.span, "Expected a concrete variant type.")
        members[i] = EnumMember{name=v.name, span=v.span}
    }
    fields := make([]StructField, 2)
    fields[0] = StructField{name="$discriminant", t=EnumSpecifier{members=members, span=span}, span=span}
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
    if len(fields) < 2 do fail_at(start, "Expected at least two result types.")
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
    if len(rhs) != 1 && len(rhs) != len(lhs) {
        fail_at(span, "Different numbers of targets and values.")
    }

    targets := make([]ExprId, len(lhs))
    names := make([]string, len(lhs))
    for dst, i in lhs {
        at := span_of(dst)
        sym, ident := get_expr(dst).(Symbol)
        if ident && sym.name == "_" do continue
        if declare {
            if !ident do fail_at(at, "A declaration needs names on the left.")
            names[i] = sym.name
        } else {
            name := fmt.aprintf("$dest%d_%d", span.start, i)
            address := add_expr(Reference{dst}, at)
            append(prefix, add_stmt(VarDec{name=name, value=address}, at))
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

