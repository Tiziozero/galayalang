package main

// ===========================================================================
// Expressions
// ===========================================================================


// ASTRA-6.2 Represent a typed pointer and its element count as a slice expression.
Expr :: union {
    AggregateLit,
    Binop,
    Number,
    Symbol,
    FnCall,
    GenericInst,
    FieldAccess,
    ImplicitSelector,
    Index,
    TakeSlice,
    SliceFrom,
    Cast,
    Transmute,
    TypeIdOf,
    TypeInfoOf,
    Reference,
    Deref,
    UnNot,
    UnNegative,
    FixedSizeArray,
    SliceLit, // OPUS-5.5: `[]T{a, b}`
    String,
    Len,
    SizeOf,
    BoolLitTrue,
    BoolLitFalse,
    FnLit,
    Ternary, // OPUS-5.5: `cond ? a : b`
}

// OPUS-5.5: `cond ? then_expr : else_expr`. Only the chosen branch is evaluated.
Ternary :: struct {
    cond, then_expr, else_expr: ExprId,
}

BinopKind :: enum {
    Addition,
    Subtraction,
    Multiply,
    Divide,
    Modulo,
    Equal,
    NotEqual,
    LessEqual,
    GreaterEqual,
    Less,
    Greater,
    LogicalAnd,
    LogicalOr,
    BitAnd,
    BitOr,
    BitXor,
    ShiftLeft,
    ShiftRight,
}

Binop :: struct {
    kind:         BinopKind,
    left, right:  ExprId,
}

Number :: struct { text: string }
Symbol :: struct { name: string }
String :: struct { s: string }
BoolLit :: struct { text: string }
BoolLitTrue :: distinct struct {}
BoolLitFalse :: distinct struct {}

UnNegative :: struct { expr: ExprId }
UnNot :: struct { expr: ExprId }
Reference :: struct { expr: ExprId }
Deref :: struct { expr: ExprId }

Cast :: struct {
    to:     TypeSpecifier,
    target: ExprId,
    // OPUS-5.6: made by the parser for `NAME : T : value`. Follows the rules of
    // `x: T = value` (300 doesn't fit u8, 3.7 isn't an i64), not those of cast.
    coerce: bool,
}
Transmute :: struct {
    to:     TypeSpecifier,
    target: ExprId,
}

TypeIdOf :: struct {
    t:          Maybe(TypeSpecifier), // set when written with type-only syntax
    expr:       Maybe(ExprId),        // set otherwise
    names_type: bool,                 // resolver: `expr` was a bare type name
}
TypeInfoOf :: struct { expr: ExprId }
SizeOf :: struct {
    t:          Maybe(TypeSpecifier), // set when written with type-only syntax
    expr:       Maybe(ExprId),        // set otherwise
    names_type: bool,                 // resolver: `expr` was a bare type name
}
Len :: struct { target: ExprId }

Index :: struct {
    target, index: ExprId,
}
// ASTRA-6.2 Borrow count elements from a typed pointer.
SliceFrom :: struct { pointer, count: ExprId }
TakeSlice :: struct {
    target, start, end:    ExprId,
    empty_start, empty_end: bool,
}
// `Color.RED` parses as this too: the resolver turns it into an enum member
// access when `target` names an enum type.
FieldAccess :: struct {
    target: ExprId,
    field:  string,
    result_index: int,
    unpack_count: int, // nonzero only on compiler-generated result accesses
    variant_read: VariantRead, // OPUS-5.5: only matters when target is a tagged union
}

// OPUS-5.5: how `u.name` reads a variant of a tagged union.
VariantRead :: enum {
    Assert,  // `a := u.name`: the value; panics at runtime if `name` isn't live
    With_Ok, // `a, ok := u.name`: (value, ok); value is zero when `name` isn't live
    Known,   // compiler-made, the tag was already tested (`switch v := u`)
}
// `.RED`: an enum member whose enum type comes from the context
// (`c: Color = .RED`, `c == .RED`, `f(.RED)`). The type checker resolves it
// against the expected type; with no expected type it's an error.
ImplicitSelector :: struct {
    field: string,
}

// `f::<A, B>(x)`: `type_args` are the explicit type arguments as written,
// the resolver fills `type_arg_ids`.
FnCall :: struct {
    target:         ExprId,
    args:           [dynamic]FnCallArg,
    // type_args:      []TypeSpecifier,
    // type_args_span: Span,
    // type_arg_ids:   []TypeId,
}
// `f::<A, B>`
GenericInst :: struct {
    target:         ExprId,
    args:           []TypeSpecifier,
    type_arg_ids:   []TypeId,
}
// `name` is set for `f(x = 1)` style arguments. The type checker reorders
// everything into parameter order and clears the names, so codegen only sees
// positional, full-arity calls.
FnCallArg :: struct {
    expr:         ExprId,
    needs_boxing: bool,
    box_type:     TypeId,
    name:         string,
    name_span:    Span,
}

FieldInit :: struct {
    expr: ExprId,
    span: Span,
}
AggregateLit :: struct {
    // `Foo` or `Foo(i64)`; resolve this to get the struct type, `name` is for messages
    ty:   Maybe(TypeSpecifier),
    fields: map[string]FieldInit,
    // `Foo{1, 2}` form, in source order. The resolver moves these into
    // `fields`; unused after that.
    positional: []FieldInit,
}

// `[N]T{..}`, and `[?]T{a, b, c}` (OPUS-5.5), where the parser sets `size`
// to the element count.
FixedSizeArray :: struct {
    size: int,
    // set when the size is a constant expression (`[MAX_COUNT]byte{}`);
    // the resolver folds it into `size` and clears this
    size_expr:   Maybe(ExprId),
    ty:          TypeSpecifier,
    initialiser: []ExprId,
}

// OPUS-5.5: `[]T{a, b, c}`, a slice over a new backing array that holds the
// elements: a local in a function (lives as long as one would), static storage
// at the top level. `[]T{}` is the empty slice and has no backing array, since
// a fixed size array can't be empty.
SliceLit :: struct {
    ty:          TypeSpecifier, // the element type
    initialiser: []ExprId,      // nil for `{}`
}

// Anonymous function. Both forms produce this node:
//   fn(i: i32, j: i32): i32 { return i + j }
//   fn(i: i32, j: i32): i32 => i + j      (desugared to `{ return <expr>; }`)
FnLit :: struct {
    using signature: FnDecSignature,
    span:  Span,
    block: Block,
}

// ===========================================================================
// Type specifiers
// ===========================================================================

TypeSpecifier :: union {
    BaseType,
    PointerType,
    FixedArreySpecifier,
    SliceSpecifier,
    AnySpecifier,
    FnSpecifier,
    StructSpecifier,
    ResultsSpecifier,
    UnionSpecifier,
    EnumSpecifier,
    GenericSpecifier,
    GenericInstSpecifier,
}

BaseType :: struct { ident: string, span: Span }
PointerType :: struct { ptr: ^TypeSpecifier, span: Span }
FixedArreySpecifier :: struct {
    size:      int,
    size_expr: Maybe(ExprId),
    base:      ^TypeSpecifier,
    span:      Span,
}
SliceSpecifier :: struct { base: ^TypeSpecifier, span: Span }
AnySpecifier :: struct { span: Span }
GenericSpecifier :: struct { name: string, span: Span }
GenericInstSpecifier :: struct {
    name: string,
    args: [dynamic]TypeSpecifier,
    span: Span,
}
FnSpecifier :: struct {
    span: Span,
    using signature: ^FnDecSignature,
}
ResultsSpecifier :: struct {
    types: []TypeSpecifier,
    span: Span,
}
StructSpecifier :: struct {
    fields: []StructField,
    span:   Span,
}
UnionSpecifier :: struct {
    fields: []StructField,
    span:   Span,
    tagged: bool, // OPUS-5.5: `union tagged { ... }`, an anonymous tagged union
}
// `enum { A, B = 5, C }` or `enum: u8 { A, B }`
EnumSpecifier :: struct {
    backing: ^TypeSpecifier, // nil unless written (`enum: u8 {..}`)
    members: []EnumMember,
    span:    Span,
}
// `value` is the expression as written; the resolver folds it (like a
// `::` constant). Members without one continue from the previous member.
EnumMember :: struct {
    name:  string,
    span:  Span,
    value: Maybe(ExprId),
}

// ===========================================================================
// Statements
// ===========================================================================

Stmt :: union {
    VarDec,
    Assignment,
    Return,
    ExprId,
    IfElse,
    WhileLoop,
    ForLoop,
    BreakStmt,
    ContinueStmt,
    ComptimeIf,     // OPUS-5.5: @if / @switch inside a function
    ComptimeForLoop,    // MEEEEEEEEEE
    ComptimeAssert, // OPUS-5.5: @assert inside a function
}

Block :: struct { stmts: []StmtId }

// OPUS-5.5: @if / @switch inside a function body. Every branch is parsed;
// the typechecker picks one, and only that one is resolved, checked and lowered.
// Names declared in it stay visible after it (no new scope).
ComptimeBranch :: struct {
    cond:   Maybe(ExprId), // @if / else if; nil for `else` and in a @switch
    values: []ExprId,      // @switch `case a, b:`; empty for `case:`
    block:  Block,
}
ComptimeIf :: struct {
    subject:  Maybe(ExprId), // set for @switch
    branches: []ComptimeBranch,
    chosen:   int,           // typechecker: index of the taken branch, -1 for none
    decided:  bool,          // typechecker: chosen is set
}
// MEEEEE
ComptimeForLoop :: struct {
    names: []struct{name: string, span: Span, oid: ObjId},
    expr: ExprId,
    block: Block,

    values: []CtValue,
    expanded: []Block,
}
// OPUS-5.5: `@assert(cond)` / `@assert(cond, "message")`, in a body or at the top level.
ComptimeAssert :: struct { cond: ExprId, message: string }

VarDec :: struct {
    name:  string,
    type:  Maybe(TypeSpecifier),
    value: ExprId,
    // For parallel assignment temporaries, the captured destination pointer
    // provides the expected type before any stores take place.
    destination: Maybe(ExprId),
    unpack_count: int, // only the single RHS temporary of a parallel assignment
    // OPUS-5.5: the subject temporary of `switch v := u`; it must be a tagged union (named or anonymous).
    variant_switch: bool,
    assign_target: bool, // OPUS-5.6: the address of one target of `a, b = ..`, which must be writable
}
Assignment :: struct {
    kind:         BinopKind,
    compound:     bool,
    target, value: ExprId,
}
Return :: struct { expr: Maybe(ExprId), multiple: bool }
BreakStmt :: struct { label: string }
ContinueStmt :: struct { label: string }

AltCon :: struct { cond: ExprId, block: Block }
IfElse :: struct {
    base_cond:       ExprId,
    base_block:     Block,
    alt:            []AltCon,
    has_else_block: bool,
    else_block:     Block,
}
WhileLoop :: struct { cond: ExprId, block: Block }
ForLoop :: struct { names: []struct{name: string, span: Span, oid: ObjId}, expr: ExprId, block: Block }

// ===========================================================================
// Functions
// ===========================================================================

FnDecParam :: struct {
    name: string,
    t:    TypeSpecifier,
    span: Span,
    default:  Maybe(ExprId), // the default value expression, as written
    inferred: bool,          // `name := expr`: `t` is a placeholder, the type comes from `default`
}
// A name declared in `fn f::<$K, $V>(..)`.
GenericParam :: struct {
    name: string,
    span: Span,
}
FnDecSignature :: struct {
    name:                string,
    params:              []FnDecParam,
    ret_ty:              Maybe(TypeSpecifier),
    is_variadic:         bool,
    variadic_ty:         TypeSpecifier,
    variadic_param_name: string,
    variadic_param_span: Span,
    // explicit type params, only on named fn items
    generics:            []GenericParam,
}

// ===========================================================================
// Top-level items
// ===========================================================================

Item :: union {
    Import,
    Forward,
    TypeAlias,
    StructDec,
    EnumDec,
    FnDec,
    ExternFnDec,
    GlobalVarDec,
    ConstDec,
    ComptimeAssert, // OPUS-5.5: top-level @assert, checked once the module is resolved
}

StructField :: struct { name: string, t: TypeSpecifier, span: Span }
StructDec :: struct {
    name:     string,
    generics: []GenericParam, // explicit `struct Name($T, $G)`; nil when absent
    fields:   []StructField,
    is_union: bool, // OPUS-5.5: `union Name { ... }`, a named (nominal) C union
}
// `enum Name { A, B }` / `enum Name: u8 { A, B = 5 }`
EnumDec :: struct {
    name:    string,
    backing: ^TypeSpecifier, // nil unless written
    members: []EnumMember,
}
FnDec :: struct {
    using signature: FnDecSignature,
    span:        Span,
    block:       Block,
    export_name: bool, // OPUS-5.5: `export fn`: the C symbol is the name itself, not mangled
}
ExternFnDec :: struct {
    using signature: FnDecSignature,
    span: Span,
}
GlobalVarDec :: struct {
    name:  string,
    type:  Maybe(TypeSpecifier),
    value: ExprId,
}
// `limit :: 100;` / `ratio : f32 : 0.5;`
// OPUS-5.6: with a type, `value` is a Cast with `coerce` set, so every use has that type.
// The resolver folds the value and replaces every use with a literal; the
// item is dropped afterwards, so later passes never see it.
ConstDec :: struct {
    name:  string,
    type:  Maybe(TypeSpecifier),
    value: ExprId,
}
Import :: struct { fname, alias: string, symbols: []string, imports_all: bool }
Forward :: struct { i: ItemId }
TypeAlias :: struct {
    new_name: string,
    ty:       TypeSpecifier,
}

AST :: struct { items: [dynamic]ItemId }
