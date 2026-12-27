# Gala language and compiler guide

This guide follows one program from source to a checked function body. The examples use Gala. Names such as `resolve_stmt`, `tc_expr` and `TypeId` refer to the compiler, which is written in Odin.

## A complete program

```gala
struct Point { x: i32, y: i32 }

fn move(p: Point, dx: i32 = 1): Point {
    return {x = p.x + dx, y = p.y}
}

fn main(): i32 {
    origin: Point = {0, 2}
    next := move(origin)
    if next.x != 1 || next.y != 2 { return 1 }
    return 0
}
```

Read the line `next := move(origin)` in three steps. The resolver links `move` to the function declaration and `origin` to the local object. The checker matches the argument to `p` and sees that `dx` has a default. The call returns `Point`, so the checker assigns that type to `next`. The following statement can immediately look up `next.x`.

The two bare literals get their types from different places. The declaration of `origin` supplies `Point` to `{0, 2}`. The return type of `move` supplies `Point` to its named literal. In both cases the fields supply the type `i32` to any untyped integers.

## Compiler order

Start with `galac build example.gala` to build a program or `galac run example.gala` to build and run it. The examples below are independent fragments unless they include a complete `main`.

A module has a declaration phase and a checking phase. Inside a function, resolution and checking alternate **one statement at a time**.

| Order | Procedure | Work completed |
| --- | --- | --- |
| 1 | `handle_file` → `lex_file` → `parse_tokens` | Read the file, tokenize it and build its syntax tree. Process imports as the parser reaches them. Choose top-level conditional declarations. A top-level condition can use earlier constants and imports. It cannot depend on a later declaration in the same file. |
| 2 | `resolve_module_ast` → `forward_items` | Register names for functions, globals, constants, structs, unions and enums. Register aliases as pending. Import selected names or all exports. |
| 3 | `resolve_items` | Resolve function signatures, global annotations and initializer names, aliases, constant expressions, fields and enum bodies. Register generic templates. |
| 4 | End of `resolve_module_ast` | Check completed layouts for recursive storage, check tagged payloads and evaluate top-level assertions. |
| 5 | `typecheck_module` → `tc_items` | Check globals first, then function defaults that can be checked now, then ordinary function bodies and explicitly typed constants. |
| 6 | `tc_function_body` → `tc_stmts` | Resolve each statement, then check it. Enter child scopes as needed. Once the body is checked, verify the required return paths. |
| 7 | `resolve_and_typecheck_generics` | Drain queued specializations. Each body gets a fresh syntax tree and concrete type bindings. Checking it can queue more bodies. |
| 8 | `check_exports` and `check_has_main` | Check exported names across modules. An executable also needs an entry point. |
| 9 | `lower_program` → `emit_c` | Convert checked expressions, calls, types and control flow into intermediate representation (IR). Write C. With `-emit-c` the build ends here. Otherwise the driver invokes the native toolchain. |

These dependencies explain why a function can call a later function, yet a local cannot read another local declared later. Forward registration gives a name an identity. An operation that needs completed fields, a concrete size or an inferred value type must wait for that information.

### What the compiler records

| Record | Meaning | Example |
| --- | --- | --- |
| `ObjId` | Identity of a declared value | A parameter, variable, constant or function |
| `TypeId` | Index of a type in the compiler's type table | The compiler's entry for `Point` |
| `ExprId` | Identity of one syntax node | Two uses of `origin` have separate expression IDs |
| `expr_objects[id]` | Object referred to by a value expression | The parameter named `p` |
| `expr_types[id]` | Type supplied by resolution or a type query's operand | For `@size_of(Point)`, this is `Point` |
| `tc_types[id]` | Result of checking the expression | For that same query, initially an untyped integer |
| `call_instances[id]` | Template and concrete specialization for a generic call | The selected instance of `pick` |

An internal `TypeId` is a handle. Use `types_equal` when asking whether types are equivalent. Separate functions can hold different default expressions and therefore have different internal entries even when their signatures compare equal.

## Names, modules and scope

```gala
import "core/core.gala"
import { println } from "core/fmt.gala"
```

An import pauses the current parse until the imported module has been parsed, resolved and checked. Already completed modules are reused. A cycle through a file still being parsed is an error. Paths beginning with `./` or `../` start from the importing file's directory. A plain path starts from the working directory and can fall back to the directory containing the compiler. Absolute paths are used directly.

An ordinary import makes exported declarations visible in this module. A `forward import` also exposes them to importers. Repeating the same import is fine if it resolves to the same declaration. Another declaration with the same name conflicts.

Objects and types have separate lookup tables but share a rule against shadowing. A declaration cannot reuse a name visible from a parent scope. Sibling blocks can each use the same local name. A local initializer is resolved before its new variable is inserted.

An alias such as `alias Count = i64` gives an existing type another name. Resolving one pending alias can resolve another. A cycle is an error. A named struct or enum introduces its own identity even if another declaration has identical members. Anonymous aggregates with the same ordered structure can share a type.

A function literal can use module values and enclosing type names. It cannot capture an enclosing stack variable or declare generic parameters. Its arguments and body have their own scope.

## Declarations and literals

The built-in numeric types are `i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32`, `u64`, `f32` and `f64`. The prefix gives the kind and the number gives the bit width. `byte` is a distinct one-byte type. The base scope also provides `bool`, `string`, `rawptr`, `any` and `void`. A function without a result returns `void`. A field or array element needs a type with storage.

| Source | Meaning |
| --- | --- |
| `n := 7` | Infer the variable's type. A bare integer defaults to `i64`. |
| `n: u8 = 7` | Use the declared destination type. |
| `N :: 7` | Bind a constant expression. A use can get its type from context. |
| `N : u8 : 7` | Bind a constant with a fixed type. |
| `a, b := pair()` | Bind two results. Use `_` to discard one. |
| `a, b = b, a` | Compute the sources before updating the destinations. |

A global variable needs an initializer the compiler recognizes as known at compile time. A local initializer can call functions and read runtime state. In either location a variable declaration creates storage. A constant declaration supplies an expression at each use.

Constants are expanded in the declaring module's scope. A local at the use site cannot change the meaning of a name inside the constant. The resolver checks cycles, clones expressions for individual uses and can cache a folded literal. The root keeps the use site's source location.

### How an expression gets its type

1. `tc_expr(id)` checks children and records an initial result. Some leaves still need a type from their surroundings.
2. When there is a destination, `apply_expected_type(id, want)` calls `assignable` to determine the type to give the expression. A destination of `any` keeps the concrete type of the value it carries.
3. `propagate_type` applies that choice to the relevant children. A numeric sum can pass the same type to both operands. A comparison returns `bool`, so the checker determines its operands' common type separately.
4. Without a destination, `get_assignable_default_type` chooses `i64` or `f64` for an untyped number. A bare selector such as `.idle` or a bare aggregate such as `{1, 2}` needs more context.

```gala
a := 1 / 2
b: f64 = 1 / 2
c := cast(f64)a
```

Here `a` gets integer division and holds zero. The destination of `b` supplies a floating-point context, so the result is 0.5. The cast in `c` converts the already computed zero. A typed operand such as an `i32` variable generally fixes the type of a compatible literal beside it. Two different concrete numeric types require an explicit conversion.

### Numbers and widths

The checker asks whether the expression can take the requested **type**. It never requires the integer value to fit that width. An unsigned integer keeps the low bits. A signed integer interprets the same bits in two's complement. The sign on `-1` is a unary operator.

| Gala | Result | Reason |
| --- | --- | --- |
| `n: u8 = 300` | 44 | The low eight bits of 300 are 44. |
| `n: i8 = 128` | −128 | Bit 7 is the sign bit. |
| `n: u16 = -1` | 65535 | Every low bit is set. |
| `n: u8 = 300 / 2` | 150 | A pure untyped integer expression can finish before narrowing. |
| `n := cast(u8)300 / 2` | 22 | The cast makes the left operand 44 before division. |
| `X : u8 : 255` followed by `Y :: X + 1` | 0 | The typed operand fixes the arithmetic width. |
| `n: u8 = len(view)` for 300 elements | 44 | The same conversion applies to a runtime length. |
| `enum E: u8 { last = 255, next }` | `E.next` has value 0 | Explicit values and implicit increments use the enum's backing width. |

A type annotation, assignment target, parameter, return slot, array element or field can all supply a width. For `level: u8 = 0`, the comparison `level == 256` is true because the right operand becomes a `u8`. Two concrete types still need a conversion. Given `wide: u16 = 300`, use `x := cast(u8)wide`. Assigning `wide` directly to a `u8` fails even if its current value is small.

`len`, `@size_of` and `@type_id` start as untyped integers. Their result type and the time at which the value becomes available are separate questions. A fixed array carries its length in its type. A string or slice can require a runtime length read. During compile-time evaluation the compiler can compare type identities before the runtime table has assigned them numbers.

**Where the bits change.** The lexer validates the digits. `parse_integer_literal` accumulates the low 64 bits of decimal, hexadecimal and binary integer tokens. That is the widest integer storage type. This is fixed-width arithmetic, so discarded high bits cannot be recovered by later operations. `const_typed_value` and `truncate_integer` apply the chosen width to known results. Lowering emits an integer literal or a conversion at the selected width. The C backend stores integers in unsigned containers and uses signed interpretations where an operator needs them.

**When evaluation is required.** These two functions illustrate the boundary.

```gala
fn ordinary(): i64 { return 10 / 0 }  // Accepted. Do not call it.
fn needs_layout() { a := [10 / 0]i64{} }  // Error while computing the size.
```

An ordinary index, slice, shift, division or remainder gets typechecked even when its operands are literal numbers. Gala adds no runtime guard. Invalid operations can crash, access unrelated memory or produce an unpredictable result. Integer truncation does not make them safe.

Optional folding can leave an expression in place. A directive, enum initializer or array extent that actually needs a value must be evaluated. Division or remainder by zero, an invalid shift count or an invalid collection access there produces a source diagnostic. A skipped operand of `@assert(true || 1 / 0 == 5)` is never evaluated. Fixed extents still need to be known, positive integers, and the initializer must fit the array's shape.

### Operators

Binary operators bind in this order, from tightest to loosest. Operators on the same row group from the left.

1. `*`, `/`, `%`, `&`, `<<`, `>>`
2. `+`, `-`, `|`, `~` (bitwise XOR)
3. `==`, `!=`, `<`, `<=`, `>`, `>=`
4. `&&`
5. `||`

For example, `1 + 2 << 3` groups as `1 + (2 << 3)`. Parentheses make the intended grouping explicit. The conditional expression `condition ? yes : no` checks both alternatives and evaluates the selected one.

### Literal forms

- `true` and `false` are booleans. Conditions require a boolean.
- A string stores bytes and a length. `len("🙂")` is 4 and the character literal `'🙂'` denotes the numeric code point 128578. Embedded zero bytes count. Indexing a string returns a byte. String equality compares the contents.
- Decimal, hexadecimal and binary integers can appear in the same expression. `0xff` and `0b11111111` both denote 255.
- `Mode.idle` names a known enum member. `.idle` needs an expected enum. In `m: Mode = flag ? .idle : .run`, the checker verifies both selectors against `Mode`.
- `cast(T)x` converts a value. `transmute(T)x` reinterprets its representation subject to the compiler's representation rules.

## Arrays, slices and addresses

```gala
items := [4]i32{10, 20}
view := items[0:2]
view[1] = 7
p := &items[0]
p^ = 3
```

The array owns four elements. Missing elements are zero. The slice refers to the first two elements, so writing `view[1]` changes `items[1]`. The pointer assignment changes `items[0]`. A fixed array's extent is part of its type. `[?]i32{1, 2}` infers the extent from the initializer. A slice `[]i32` carries its length as a value.

A slice starts at an inclusive lower bound and ends before the upper bound. Omit either bound to use the corresponding endpoint. `@slice(p, n)` constructs a view from a typed pointer and a count of type `u64`. It provides no ownership information.

A typed pointer `^T` identifies the type of the value at its address. `&x` takes an address and `p^` reads or writes its target. A constant integer can stand for a pointer, as in `p != 0`. A runtime integer address needs an explicit cast. A `rawptr` alone supplies no element type to `@slice`.

An assignment needs a writable location. Parameters and loop bindings are read-only. A fixed array element inherits the array's addressability. A slice can refer to writable elements even when its binding cannot be reassigned. String bytes cannot be assigned through string indexing.

Gala checks a returned slice's type and leaves its lifetime to the caller and callee. Both `return a[:]` and `s := a[:]; return s` compile for a local array `a`. Neither form extends the array's lifetime. Once the function returns, the caller cannot safely access those elements.

## Structs, enums and unions

```gala
struct Reading { channel: i32, value: i64 }
enum Mode: u8 { idle, sampling = 4, done }
union Bits { whole: u32, real: f32 }
union Event tagged { reading: Reading, message: string }
```

A struct literal supplies every field, either by name or by position. The resolver rejects duplicate names and mixed styles. With an explicit type, the checker can validate a field immediately. With a bare literal it records names and initial types, matches that shape against the eventual destination, then passes each field its type. Array and slice literals use the element type for every position.

An enum has an integer backing type, defaulting to `i64`. In this example `Mode.idle` is 0, `Mode.sampling` is 4 and `Mode.done` is 5. Two named enums remain distinct even if the backing type and member values coincide.

A raw union overlays its fields. A tagged union also records which variant is active. Both use one named field for initialization. Only the tagged form supports a variant test or checked extraction.

```gala
event := Event{message = "ready"}
text, ok := event.message
if ok && event == .message { /* use text */ }
```

A failed checked read supplies the zero value of the requested payload and `false`. In `event == .message`, the selector gets the tag type while `event` keeps its union type. The checker disallows writing through a tagged projection. Assign a new union value to change variants.

Internally the tagged representation has a discriminant and a payload union. Code that needs these uses `tagged_union_tag_type` and `tagged_union_payload_type`. Field access also handles enum names and compiler-generated result extraction, so a dot in the source does not always mean a struct lookup.

## Functions, arguments and results

```gala
fn divide(n, d: i64): i64, i64 { return n / d, n % d }
fn increment(n: i64): i64 => n + 1
fn scale(n: i64, factor := 2): i64 { return n * factor }
```

A call first matches positions and names to parameter slots. `CallMatch` records the source index for each slot, with `-1` for an omitted default. The checker visits supplied expressions in source order. For a generic call it then infers a signature before checking each value against the chosen parameter type.

- Positional arguments fill required parameters first. With no variadic parameter, later positional arguments can fill defaults. Named arguments must refer to defaulted parameters and follow positional arguments.
- With a variadic parameter, remaining positional arguments go into the pack. Override a following default by name. Inside a Gala function the pack behaves as a slice. C variadics use the C calling convention.
- A default expression sees its declaration environment. It cannot read another parameter's value. A default with side effects runs only when omitted. Typechecking a default and executing it are separate events.
- A function literal such as `fn(n: i64): i64 => n + 1` is a value. Its signature is compared structurally. Defaulted slots and variadic conventions matter for callbacks.
- `q, r := divide(7, 3)` binds two results. `q, _ := divide(7, 3)` still executes the call once. A function can directly return a call with matching results. A single-value expression cannot silently select the first result.

### Why a variadic generic can type a default

```gala
fn pick(xs: ..$T, count: T = 1): T { return count }

fn main(): i32 {
    a: u8 = pick(cast(u8)7, 2)
    b: i32 = pick(cast(i32)8, count = -4)
    if a != 1 || b != -4 { return 1 }
    return 0
}
```

| Step | First call | Second call |
| --- | --- | --- |
| Resolve the signature | `..$T` declares the name `T` before `count: T` is resolved. | The same template is reused. |
| Match the arguments | Both values belong to `xs`. | The first goes into `xs`. The named argument overrides `count`. |
| Infer the binding | The typed first value fixes `T = u8`. The literal 2 follows it. | The typed first value fixes `T = i32`. The override contributes no binding. |
| Check the default or override | The omitted default supplies 1 as a `u8`. | The supplied expression gives −4 as an `i32`. |

The declaration of a type parameter and the choice of its concrete type happen at different times. Without any variadic inputs, `pick(count = 9)` has no source for `T`. The destination of the call cannot supply it either.

### Generic types and specialization

```gala
struct Box::<$T> { value: T }
fn get_value(box: Box::<$T>): T { return box.value }
fn twice::<$T>(x: T): T { return x + x }
```

Use `$T` to declare a type parameter and `T` to refer to it. A call can supply explicit arguments with `twice::<i32>(4)` or let the inputs determine them. A standalone function value such as `f := twice::<i32>` needs a complete set of bindings.

1. `solve_generic_bindings` installs explicit type arguments and matches required and variadic argument types. A supplied or omitted default never declares a new binding.
2. `unify` walks the pattern and the actual type together. For a pointer it matches pointees. For a fixed array the extents must agree. Named generic aggregates must come from the same template. A concrete argument can refine an earlier untyped binding.
3. After matching, remaining numeric bindings take their default types. Missing parameters are errors. `unify` returns success and a message. The binding map holds the inferred types.
4. `instantiate_generic_fn` reuses an instance with equivalent final bindings. Otherwise substitution builds a concrete signature and queues the body. The resolver checks type-dependent defaults and the body on a fresh copy for that instance.
5. Generic aggregates use a separate cache. An instance is registered before its fields are substituted so a recursive pointer can find it. Recursion by value would require an infinitely large object.

## Control flow and evaluation order

`if` and `while` take booleans. A numeric `for i in n` starts at zero and excludes the upper bound. Iterating a collection can bind an element and its index. A labelled loop such as `'outer for i in n` can be targeted with `break 'outer` or `continue 'outer`. A named conditional can be left with a break.

```gala
fn describe(e: Event): i64 {
    switch value := e {
    case .reading: return value.value
    case .message: return len(value)
    }
    return -1
}
```

Here each branch gives `value` the type of the selected payload. In ordinary conditionals both branches are checked. The runtime evaluates only the selected branch. Short-circuiting `&&` or `||` can skip evaluation of the right operand, but names there still have to resolve.

The evaluation-order tests require left-to-right argument, operand and array-element evaluation. An assignment selects its destination before evaluating the value. This matters when the right side changes an index used on the left. The checker separately records jump targets so the return-path analysis can distinguish a loop that may break from one that cannot fall through.

## Directives, reflection and interoperation

| Form | Purpose |
| --- | --- |
| `@if(WINDOWS) { ... } else { ... }` | Select code during compilation. Inside a function the selected statements share the surrounding scope. |
| `@switch` | Choose a branch using a compile-time value. |
| `@for i in 4 { ... }` | Iterate over a known count. A collection can supply a value and an optional index. |
| `@assert(@size_of(i64) == 8)` | Require a condition explicitly. A module assertion runs after layouts are complete. A generic body assertion runs with concrete bindings. |
| `@size_of(T)` | Size in bytes. A value expression can also supply the type. |
| `@type_id(T)` | Type identity. Aliases compare equal to their underlying types. Use identity comparisons instead of hard-coded numbers. |
| `@type_info(T)` | Inspect compile-time metadata. Some runtime IDs become available only when the program is built. |
| `type_info(@type_id(x))` | Look up runtime type information with the core module available. |
| `@link(WINDOWS, "user32")` | Link a library conditionally at module level. |

The compiler uses two entry points for directives. While parsing top-level conditions, `ct_early_eval` can see the platform, earlier constants and available imports. In checked code, `ct_prepare` resolves and checks an expression and `ct_interpret` reads the resulting tree. It can work with literal collections and fields. It cannot run arbitrary functions, follow pointers or read an ordinary variable's current value.

An `any` carries a data pointer and type ID. Inspect the ID before interpreting the pointer. A query on a local's type can be answered even if the local's runtime value is unknown. That is different from reading the local's value in a compile-time condition.

An `extern fn` names a foreign function. It cannot be generic or declare defaults. A C variadic signature needs a fixed parameter. An `export fn` exposes a stable C name, so generic functions, reserved names and duplicate exports are rejected. The entry point is the `main` belonging to the file being built. An imported module's own `main` does not replace it.

## Where to look when something fails

| Symptom | First place to look | Example in the test suite |
| --- | --- | --- |
| A number has unexpected bits | `parse_integer_literal`, `const_binop`, `truncate_integer` and `lower_expr` | `language/numeric_truncation.gala` |
| A numeric operation fails only in a directive | `ct_interpret`, `ct_bound` and `ct_apply` | `language/unchecked_operations.gala` and `reject/comptime.gala` |
| A type name is missing inside a default | `resolve_function_signature` and `resolve_default_params` | `language/edge_defaults.gala` |
| A name is visible too early or too late | `forward_items`, `resolve_stmt` and `tc_stmts` | `language/edge_scope.gala` |
| The literal took the wrong type | `tc_expr`, `apply_expected_type`, `propagate_type` | `language/bindings.gala` |
| A bare literal behaves differently from a typed one | `tc_aggregate_lit`, `untyped_struct_fits`, `propagate_aggregate` | `language/untyped_lists.gala` |
| A variadic or named argument went to the wrong slot | `match_call_args` and `tc_call_args` | `language/default_args_generics.gala` |
| A generic instance has the wrong type | `unify`, `ty_fill_from_generics`, `bindings_equal` | `language/generics.gala` |
| A test of a variant behaves like a field read | `tc_variant_test` and `tc_variant_read` | `language/tagged_unions.gala` |
| A side effect ran twice or out of order | Check how lowering preserves evaluation order | `language/evaluation_order.gala` |
| A directive cannot see a declaration | Check whether it runs during module reading, after layout, or inside a checked body | `language/comptime_eval.gala` |

Run `python tests/run.py --list` to inspect discovery. With a built compiler, use `python tests/run.py variadic_binding` for the worked example or `python tests/run.py` for the suite. The runner uses the comment directives in each case to decide whether to run a program or expect a diagnostic.
