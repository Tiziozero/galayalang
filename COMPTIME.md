# Compile-time branching for Gala

## First target

Keep the current module-level @if for platform checks. Add statement-level @if inside generic functions. The following is proposed syntax, not part of the tagged-union patch.

```gala
fn hash_item::<$T>(key: T): u64 {
    h := HASH_BASE;
    @if (T == string) {
        data := cast([]byte)key;
        hash_bytes(&h, data);
    } else if (is_integer(T) || T == byte) {
        copy := key;
        hash_bytes(&h, slice_from(cast(^byte)&copy, size_of(T)));
    } else {
        @error("Unsupported map key", T);
    }
    return h;
}
```

This sketch omits the existing string length suffix. Keep that suffix if existing hash values must remain stable. Equality can use the same predicate to select byte comparison for strings and direct equality for integers. Keep the map's function values initially so that only the implementations change. Later, direct calls can remove indirect dispatch if custom hashing is unnecessary.

## Pipeline

1. Parse all branches into a ComptimeIf statement with condition, branches and spans. Extend the AST and generic clone visitor. Parse syntax in every arm. Keep the module directive parser separate because it skips tokens before types exist.
2. Bind generic parameters on a fresh instance. Evaluate the condition once concrete type IDs exist, before resolving branch-local names or checking the body. For a non-generic function, do this during ordinary statement resolution. Never mutate the shared template.
3. Begin with a small evaluator over booleans, integers, type identity, size_of, is_integer, short-circuit operators and existing constants. Use types_equal and target layout routines. Reject runtime inputs, invalid sizes and unsupported calls at the condition span. Add @error for a selected unsupported case.
4. Resolve and type-check only the selected block in its own scope. Store the choice on the instance. Return analysis, loop checks and generic instantiation must visit only that block. The string cast above should never be checked for i64.
5. Lower the selected statements directly. No IRIf, type_info table lookup or unused helper instantiation should result from this directive. IR folding remains useful for ordinary expressions when both paths are well typed.
6. Test two instantiations in both orders, invalid code in a discarded arm, malformed syntax in either arm, unsupported keys, branch-only returns, nested @if and runtime-dependent conditions. Inspect emitted C for dispatch and compare hashes with the original functions.

## Later milestones

Expose read-only compile-time type descriptors and variant lists, then add inline iteration over fields with fresh bindings per iteration. Prototype derived equality and hashing on a tagged union by combining its discriminant with only the active payload. Avoid hashing padding, inactive bytes or string pointers. Add recursion and evaluation budgets before supporting arbitrary compile-time function execution.
