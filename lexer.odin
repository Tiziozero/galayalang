package main

import "core:fmt"          // OPUS-5.5: character literal values
import "core:unicode/utf8" // OPUS-5.5: non-ASCII character literals

Span :: struct {
    file_name: string,
    start, end: int,
}

TokenKind :: enum {
    Ident,
    Symbol,
    Number,
    String,
    Link,
    Transmute,
    // OPUS-5.5: TypeIdOf and SizeOf token kinds removed (only @type_id / @size_of)
    TypeInfoOf,
    Keyword,
    Cast,
    Len,
    True,
    False,
    Any,
    EOF,
}
Keyword :: enum {
    Invalid,
    Alias,
    Fn,
    Return,
    If, Else,
    While,
    For,
    In,
    Extern,
    Export,
    Forward,
    Struct,
    Enum,
    Union,
    Break,
    Continue,
    Import,
    From,
    Switch, // OPUS-5.5: `switch` statement
    Case,   // OPUS-5.5: `case` label inside a switch
}

Token :: struct {
    span: Span,
    kind: TokenKind,
    text: string,
    kw: Keyword,
    nl_before: bool, // a newline sits between the previous token and this one
}

is_alpha :: proc(c: byte) -> bool {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_'
}

is_alnum :: proc(c: byte) -> bool {
    return is_alpha(c) || is_num(c)
}
is_num :: proc(c: byte) -> bool {
    return c >= '0' && c <= '9'
}

is_space :: proc(c: byte) -> bool {
    return c == ' ' || c == '\t' || c == '\n' || c == '\r'
}

hex_digit_val :: proc(c: byte) -> int {
    switch {
    case c >= '0' && c <= '9': return int(c - '0')
    case c >= 'a' && c <= 'f': return int(c - 'a' + 10)
    case c >= 'A' && c <= 'F': return int(c - 'A' + 10)
    case: return -1
    }
}
// longest match first, so `<<=` wins over `<<` and `<`
LEX_OPS_3 :: [?]string{"<<=", ">>="}
LEX_OPS_2 :: [?]string{
    ":=", "<<", ">>", "<=", ">=", "!=", "==", "||", "&&",
    "+=", "-=", "*=", "/=", "&=", "|=", "~=", "%=", "::",
}

byte_at :: proc(buf: []byte, i: int) -> byte {
    if i < len(buf) do return buf[i]
    return 0
}

match_at :: proc(buf: []byte, i: int, s: string) -> bool {
    if i + len(s) > len(buf) do return false
    for k in 0..<len(s) {
        if buf[i + k] != s[k] do return false
    }
    return true
}

keyword_token :: proc(ident: string, span: Span) -> (tok: Token, ok: bool) {
    switch ident {
    case "fn":        return Token{span=span, kind=.Keyword, kw=.Fn}, true
    case "alias":     return Token{span=span, kind=.Keyword, kw=.Alias}, true
    case "struct":    return Token{span=span, kind=.Keyword, kw=.Struct}, true
    case "enum":      return Token{span=span, kind=.Keyword, kw=.Enum}, true
    case "union":     return Token{span=span, kind=.Keyword, kw=.Union}, true
    case "return":    return Token{span=span, kind=.Keyword, kw=.Return}, true
    case "if":        return Token{span=span, kind=.Keyword, kw=.If}, true
    case "else", "otherwise":
                      return Token{span=span, kind=.Keyword, kw=.Else}, true
    case "while":     return Token{span=span, kind=.Keyword, kw=.While}, true
    case "for":       return Token{span=span, kind=.Keyword, kw=.For}, true
    case "in":        return Token{span=span, kind=.Keyword, kw=.In}, true
    case "extern":    return Token{span=span, kind=.Keyword, kw=.Extern}, true
    case "export":    return Token{span=span, kind=.Keyword, kw=.Export}, true
    case "forward":    return Token{span=span, kind=.Keyword, kw=.Forward}, true
    case "break":     return Token{span=span, kind=.Keyword, kw=.Break}, true
    case "continue":  return Token{span=span, kind=.Keyword, kw=.Continue}, true
    case "import":    return Token{span=span, kind=.Keyword, kw=.Import}, true
    case "from":    return Token{span=span, kind=.Keyword, kw=.From}, true
    case "switch":    return Token{span=span, kind=.Keyword, kw=.Switch}, true // OPUS-5.5: switch keyword
    case "case":      return Token{span=span, kind=.Keyword, kw=.Case}, true   // OPUS-5.5: case keyword
    case "cast":      return Token{span=span, kind=.Cast, kw=.Invalid}, true
    case "transmute": return Token{span=span, kind=.Transmute, kw=.Invalid}, true
    case "len":       return Token{span=span, kind=.Len, kw=.Invalid}, true
    // OPUS-5.5: `size_of` and `type_id` are no longer keywords. They only exist
    // as `@size_of(..)` and `@type_id(..)`, read by parse_comptime_expr.
    case "type_info":   return Token{span=span, kind=.TypeInfoOf, kw=.Invalid}, true
    case "any":       return Token{span=span, kind=.Any, kw=.Invalid}, true
    case "true":      return Token{span=span, kind=.True, kw=.Invalid}, true
    case "false":     return Token{span=span, kind=.False, kw=.Invalid}, true
    }
    return {}, false
}

lex_file :: proc(buf: []byte) -> [dynamic]Token {
    tokens := make([dynamic]Token, context.allocator)
    i := 0
    pending_nl := false
    last_len := 0
    for i < len(buf) {
        // a token was appended last iteration: stamp it, then reset
        if len(tokens) > last_len {
            tokens[last_len].nl_before = pending_nl
            pending_nl = false
            last_len = len(tokens)
        }
        c := buf[i]
        if is_space(c) {
            if c == '\n' do pending_nl = true
            i += 1
        } else if c == '/' && byte_at(buf, i+1) == '/' {
            // line comment: skip to end of line
            i += 2
            for i < len(buf) && buf[i] != '\n' {
                i += 1
            }
        } else if c == '/' && byte_at(buf, i+1) == '*' {
            // block comment: skip to closing */
            start := i
            // ASTRA-6.2 Scan immediately after the opener, including empty comments.
            i += 2
            for i + 1 < len(buf) && !(buf[i] == '*' && buf[i+1] == '/') {
                if buf[i] == '\n' do pending_nl = true
                i += 1
            }
            if i + 1 < len(buf) {
                i += 2 // consume the closing */
            } else {
                // ASTRA-6.2 Report the opener and finish at EOF.
                source_error(Span{current_file, start, start + 2}, "unterminated block comment")
                i = len(buf)
            }
        } else if is_num(c) {
            start := i
            prefix := byte_at(buf, i+1)

            if c == '0' && (prefix == 'x' || prefix == 'X') {
                i += 2
                digits_start := i
                for i < len(buf) && hex_digit_val(buf[i]) >= 0 {
                    i += 1
                }
                // ASTRA-6.2 Consume the whole malformed literal and diagnose it once.
                digits_end := i
                for i < len(buf) && is_alnum(buf[i]) do i += 1
                if digits_end == digits_start {
                    source_error(Span{current_file, start, i}, "expected hexadecimal digits after 0x")
                } else if digits_end < i {
                    source_error(Span{current_file, start, i}, "invalid digit in hexadecimal literal")
                }
            } else if c == '0' && (prefix == 'b' || prefix == 'B') {
                i += 2
                digits_start := i
                for i < len(buf) && (buf[i] == '0' || buf[i] == '1') {
                    i += 1
                }
                // ASTRA-6.2 Consume the whole malformed literal and diagnose it once.
                digits_end := i
                for i < len(buf) && is_alnum(buf[i]) do i += 1
                if digits_end == digits_start {
                    source_error(Span{current_file, start, i}, "expected binary digits after 0b")
                } else if digits_end < i {
                    source_error(Span{current_file, start, i}, "invalid digit in binary literal")
                }
            } else {
                // decimal integer / floating-point literal
                for i < len(buf) && is_num(buf[i]) {
                    i += 1
                }

                if byte_at(buf, i) == '.' && is_num(byte_at(buf, i+1)) {
                    i += 1
                    for i < len(buf) && is_num(buf[i]) {
                        i += 1
                    }
                }
            }

            text := cast(string)buf[start:i]
            append(&tokens, Token{
                span = Span{current_file, start, i},
                kind = .Number,
                text = text,
            })
        } else if is_alpha(c) {
            start := i
            for i < len(buf) && is_alnum(buf[i]) {
                i += 1
            }
            ident := cast(string)buf[start:i]
            span := Span{current_file, start, i}

            after_at := len(tokens) > 0 && is_symbol(tokens[len(tokens)-1], "@")

            if ident == "_" {
                // Only the assignment parser accepts a bare discard.
                append(&tokens, Token{span=span, kind=.Symbol, text=ident})
            } else if ident == "link" && after_at {
                // `link` is only special as `@link(...)`
                append(&tokens, Token{span=span, kind=.Link, kw=.Invalid})
            } else if tok, is_kw := keyword_token(ident, span); is_kw {
                append(&tokens, tok)
            } else {
                append(&tokens, Token{span=span, kind=.Ident, text=ident})
            }
        } else if c == '\'' {
            // OPUS-5.5: character literal. 'a' is the number 97, an untyped
            // integer like in C and Odin, so it works anywhere a number does:
            // `s[i] == 'a'`, `c: byte = 'a'`, switch cases, @if conditions.
            // Same escapes as strings, plus \'. A non-ASCII character gives its
            // Unicode code point ('é' is 233). The token is a Number holding the
            // value, so nothing after the lexer needs to know about chars.
            start := i
            i += 1 // opening quote
            value, count := 0, 0
            bad := false
            for i < len(buf) && buf[i] != '\'' && buf[i] != '\n' {
                ch := buf[i]
                v := 0
                if ch == '\\' {
                    if i + 1 >= len(buf) || buf[i+1] == '\n' {
                        source_error(Span{current_file, i, i + 1}, "unterminated escape sequence")
                        i += 1
                        bad = true
                        break
                    }
                    switch buf[i+1] {
                    case 'n':  v = '\n'
                    case 't':  v = '\t'
                    case 'r':  v = '\r'
                    case '0':  v = 0
                    case '\\': v = '\\'
                    case '\'': v = '\''
                    case '"':  v = '"'
                    case 'x':
                        if i + 3 >= len(buf) || hex_digit_val(buf[i+2]) < 0 || hex_digit_val(buf[i+3]) < 0 {
                            source_error(Span{current_file, i, i + 2}, "expected two hex digits after \\x")
                            bad = true
                        } else {
                            v = hex_digit_val(buf[i+2]) * 16 + hex_digit_val(buf[i+3])
                            i += 2
                        }
                    case:
                        source_error(Span{current_file, i, i + 2}, "unknown escape sequence")
                        bad = true
                    }
                    i += 2
                } else if ch < 0x80 {
                    v = int(ch)
                    i += 1
                } else {
                    r, size := utf8.decode_rune(buf[i:])
                    if r == utf8.RUNE_ERROR && size <= 1 {
                        source_error(Span{current_file, i, i + 1}, "invalid UTF-8 in character literal")
                        bad = true
                    }
                    v = int(r)
                    i += max(size, 1)
                }
                if count == 0 do value = v
                count += 1
            }
            span := Span{current_file, start, i}
            if i >= len(buf) || buf[i] == '\n' {
                // leave the newline for the outer scanner
                if !bad do source_error(span, "unterminated character literal")
                bad = true
            } else {
                i += 1 // closing quote
                span.end = i
                if !bad && count == 0 {
                    source_error(span, "empty character literal")
                    bad = true
                } else if !bad && count > 1 {
                    source_error(span, "a character literal holds one character; use \"...\" for a string")
                    bad = true
                }
            }
            if bad do value = 0
            append(&tokens, Token{span = span, kind = .Number, text = fmt.aprintf("%d", value)})
        } else if c == '"' {
            start := i
            i += 1 // consume opening quote

            out := make([dynamic]byte, context.allocator)

            // ASTRA-6.2 Distinguish an ordinary EOF from an already reported escape.
            boundary_error := false
            for i < len(buf) && buf[i] != '"' {
                ch := buf[i]

                if ch == '\n' {
                    // ASTRA-6.2 Leave the newline for the outer scanner.
                    source_error(Span{current_file, start, i}, "unterminated string literal (hit newline)")
                    break
                }

                if ch == '\\' {
                    // ASTRA-6.2 Preserve string boundaries while recovering from bad escapes.
                    if i + 1 >= len(buf) || buf[i+1] == '\n' {
                        source_error(Span{current_file, i, i + 1}, "unterminated escape sequence")
                        i += 1
                        boundary_error = true
                        break
                    }
                    esc := buf[i+1]
                    switch esc {
                    case 'n':
                        append(&out, byte('\n'))
                        i += 2
                    case 't':
                        append(&out, byte('\t'))
                        i += 2
                    case 'r':
                        append(&out, byte('\r'))
                        i += 2
                    case '\\':
                        append(&out, byte('\\'))
                        i += 2
                    case '"':
                        append(&out, byte('"'))
                        i += 2
                    case '0':
                        append(&out, byte(0))
                        i += 2
                    case 'x':
                        // \xNN: exactly two hex digits
                        if i + 3 >= len(buf) || hex_digit_val(buf[i+2]) < 0 || hex_digit_val(buf[i+3]) < 0 {
                            source_error(Span{current_file, i, i + 2}, "expected two hex digits after \\x")
                            i += 2
                            continue
                        }
                        hi := hex_digit_val(buf[i+2])
                        lo := hex_digit_val(buf[i+3])
                        append(&out, byte(hi * 16 + lo))
                        i += 4
                    case:
                        source_error(Span{current_file, i, i + 2}, "unknown escape sequence")
                        i += 2
                    }
                } else {
                    append(&out, ch)
                    i += 1
                }
            }

            if i >= len(buf) {
                if !boundary_error do source_error(Span{current_file, start, i}, "unterminated string literal (hit EOF)")
            } else if buf[i] == '"' {
                i += 1 // consume closing quote
            }

            append(&tokens, Token{
                span = Span{current_file, start, i},
                kind = .String,
                text = cast(string)out[:],
            })
        } else {
            op_len := 1
            for op in LEX_OPS_3 {
                if match_at(buf, i, op) { op_len = 3; break }
            }
            if op_len == 1 {
                for op in LEX_OPS_2 {
                    if match_at(buf, i, op) { op_len = 2; break }
                }
            }
            append(&tokens, Token{
                span = Span{current_file, i, i + op_len},
                kind = .Symbol,
                text = cast(string)buf[i:i+op_len],
            })
            i += op_len
        }
    }
    if len(tokens) > last_len {
        tokens[last_len].nl_before = pending_nl
    }
    append(&tokens, Token{
        kind = .EOF,
        span = Span{current_file, len(buf), len(buf)},
    })
    return tokens
}
