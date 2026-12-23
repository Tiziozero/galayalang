# Gala core update

Extract beside your existing core/ directory and merge the eight changed files. Keep all other modules. Rebuild callers because two data layouts changed. The tour needs no edits. Allocators are still explicit.

## Updating existing code

| Previous use | Updated use |
| --- | --- |
| Callback parameter `mode: i32` | `mode: AllocatorMode` |
| `MODE_ALLOC`, `MODE_FREE`, `MODE_FREE_ALL`, `MODE_RESIZE` | `.alloc`, `.free`, `.free_all`, `.resize` in an AllocatorMode context |
| `m.state[i] == SLOT_FULL` | `m.state[i] == .full` (SlotState also has .empty and .deleted) |
| `err.kind == NET_ERR_TIMEOUT` or `NET_OK` | `err.kind == .timeout` or `err.kind == .ok` |
| `JsonValue{JSON_NUMBER, "", x, 0}` | `JsonValue{num = x}` |
| `v.kind == JSON_STRING` | `v == .str` or `text, ok := v.str` |
| Empty JSON output placeholder | `v := JsonValue{invalid = false}` |
| `a.kind == ActionKind.Point` | `a == .point` |
| `a.data.point.x` | `p, ok := a.point` then use `p.x` when ok |
| Empty drawing command | `action_empty()` or test `a == .empty` |

The enums preserve the old numeric values and widths. NetError.os_code still holds the native code. Socket result structs and raw C bindings retain their interfaces. Use the existing drawing constructors. Action variants are empty, point, line, circle, function, function_t, function_any, transformed and text.

## Multiple results

```gala
key, rest, found := str_cut_once("port=8080", "=")
port, valid := try_parse_u64(rest)
```

str_cut_once returns borrowed strings. A missing or empty separator gives the original input, an empty suffix and false. try_parse_i64, try_parse_u64 and try_parse_f64 give zero and false on failure. Existing str_cut and parse_* functions still accept output pointers.

```gala
root, err := json_read(src, a)
if len(err.message) != 0 {
    println("{} at byte {}", err.message, err.pos)
    return
}
item, found := json_lookup(root, "name")
name, is_text := item.str
if found && is_text { println("{}", name) }
json_del(root, a)
```

JSON still supports strings, numbers and objects. The invalid tag indicates a failed read or missing key. Lookups borrow from the root. Only free the root, and release any separate json_dump string with string_del. As before, json_set stores the supplied key directly. For heap-owned objects, supply owned keys and strings compatible with json_del. The legacy json_parse and json_get signatures remain available. Only json_parse updates json_error and json_error_pos. On trailing data it now leaves the output unchanged instead of retaining a freed value. json_object returns .invalid on allocation failure.

## Regression tests

Run `galac run core_modern_test.gala` and `galac run tour.gala` beside core/. For drawing, link your usual Raylib library, for example `galac run draw_modern_test.gala -l:lib/raylib.lib` on Windows. The test exercises drawing data without opening a window. Both new tests return zero on success. Other exit codes identify the failed check.

The older Linux compiler available here needed a temporary 64-bit word alias and a slice descriptor helper in place of @target_unsigned_word and @slice. Both new tests passed on that copy. Windows-target C passed syntax checks only. The distributed files keep the native built-ins and need the newer compiler used by the attached tour.
