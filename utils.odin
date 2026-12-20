package main

import "core:strings"
import "core:fmt"


tts :: proc(t: TypeId) -> string {
    ty := get_type(t)
    if ty == nil {
        return "<invalid>"
    }

    if ty.kind == .Generic {
        return fmt.aprintf("(generic type) %s", ty.name)
    }

    if ty.name != "" {
        return ty.name
    }

    // OPUS-5.5: unnamed types print the way they are written in Gala (built-in
    // kinds normally carry their name; these are the fallbacks).
    switch ty.kind {
    case .Enum: // OPUS-5.5: unnamed types printed as Gala syntax
        sb := strings.builder_make()
        strings.write_string(&sb, "enum { ")
        for v, i in ty.enumeration.variants {
            if i > 0 do strings.write_string(&sb, ", ")
            strings.write_string(&sb, v.name)
        }
        strings.write_string(&sb, " }")
        return strings.to_string(sb)
    case .UntypedSelector: return "untyped selector"
    case .Generic:
        return "generic_type"

    case .Int64:  return "i64" // OPUS-5.5: Gala type names, not kind names
    case .Int32:  return "i32"
    case .Int16:  return "i16"
    case .Int_8:  return "i8"
    case .UInt64: return "u64"
    case .UInt32: return "u32"
    case .UInt16: return "u16"
    case .UInt_8: return "u8"
    case .Flt64:  return "f64"
    case .Flt32:  return "f32"
    case .Any:    return "any"
    case .String: return "string"

    case .Invalid:
        return "invalid"
    case .UntypedInteger:
        return "untyped integer"
    case .UntypedFloat:
        return "untyped float"
    case .UntypedStruct:
        return "untyped struct"
    case .Void:
        return "void"

    case .Bool, .Rune, .Byte:
        return ty.name

    case .Pointer:
        return fmt.aprintf("^%s", tts(ty.ptr))

    case .Slice:
        return fmt.aprintf("[]%s", tts(ty.slice.type))

    case .FixedSizeArray:
        return fmt.aprintf(
            "[%d]%s",
            ty.fixed_size_array.size,
            tts(ty.fixed_size_array.type),
        )

    case .Union:
        sb := strings.builder_make()
        strings.write_string(&sb, "union { ")

        for field, i in ty.union_fields {
            if i > 0 {
                strings.write_string(&sb, ", ")
            }
            strings.write_string(&sb, field.name)
            strings.write_string(&sb, ": ")
            strings.write_string(&sb, tts(field.type))
        }

        strings.write_string(&sb, " }")
        return strings.to_string(sb)

    case .Struct:
        sb := strings.builder_make()
        if is_result_record(ty) {
            strings.write_string(&sb, "(")
            for field, i in ty.structure.fields {
                if i > 0 do strings.write_string(&sb, ", ")
                strings.write_string(&sb, tts(field.type))
            }
            strings.write_string(&sb, ")")
            return strings.to_string(sb)
        }
        // OPUS-5.5: an anonymous tagged union prints as written, not as its hidden struct
        if is_tagged_union(ty) {
            strings.write_string(&sb, "union tagged { ")
            for v, i in get_type(ty.structure.fields[1].type).union_fields {
                if i > 0 do strings.write_string(&sb, ", ")
                strings.write_string(&sb, v.name)
                strings.write_string(&sb, ": ")
                strings.write_string(&sb, tts(v.type))
            }
            strings.write_string(&sb, " }")
            return strings.to_string(sb)
        }
        strings.write_string(&sb, "struct { ")

        for field, i in ty.structure.fields {
            if i > 0 {
                strings.write_string(&sb, ", ")
            }

            strings.write_string(&sb, field.name)
            strings.write_string(&sb, ": ")
            strings.write_string(&sb, tts(field.type))
        }

        strings.write_string(&sb, " }")
        return strings.to_string(sb)

    case .Function:
        fn := ty.fn
        sb := strings.builder_make()

        if fn.is_extern {
            strings.write_string(&sb, "extern ")
        }

        strings.write_string(&sb, "fn")

        // OPUS-5.5: generic parameters as written: fn::<$T>(..)
        if len(fn.type_args) > 0 {
            strings.write_string(&sb, "::<") // OPUS-5.5: generic parameters as written
            for arg, i in fn.type_args {
                if i > 0 do strings.write_string(&sb, ", ") // OPUS-5.5: Gala syntax for function types
                strings.write_string(&sb, "$")
                strings.write_string(&sb, arg.name)
            }
            strings.write_string(&sb, ">")
        }

        strings.write_string(&sb, "(")
        for arg, i in fn.args {
            if i > 0 do strings.write_string(&sb, ", ") // OPUS-5.5: Gala syntax for function types
            if arg.name != "" {
                strings.write_string(&sb, arg.name)
                strings.write_string(&sb, ": ")
            }
            strings.write_string(&sb, tts(arg.ty))
        }

        // OPUS-5.5: variadic as written: `values: ..i64` (was `...values: i64`)
        if fn.is_variadic {
            if len(fn.args) > 0 do strings.write_string(&sb, ", ") // OPUS-5.5: variadic as written
            if fn.variadic_name != "" {
                strings.write_string(&sb, fn.variadic_name)
                strings.write_string(&sb, ": ")
            }
            strings.write_string(&sb, "..") // OPUS-5.5: `..T`, not `...`
            strings.write_string(&sb, tts(fn.variadic_ty))
        }

        // OPUS-5.5: parameters with a default were left out, so
        // fn(a: i32, b: i32 = 1) printed as fn(a: i32). The value is not
        // printed, only that there is one.
        for d, i in fn.default_args {
            if i > 0 || len(fn.args) > 0 || fn.is_variadic do strings.write_string(&sb, ", ")
            strings.write_string(&sb, d.name)
            strings.write_string(&sb, ": ")
            strings.write_string(&sb, tts(d.ty))
            strings.write_string(&sb, " = (default)")
        }
        strings.write_string(&sb, ")")

        // OPUS-5.5: no `: void` for a function without a result, and several
        // results as written, `: i64, bool` (a result record otherwise
        // prints as `(i64, bool)`)
        ret := get_type(fn.ret_ty)
        if ret.kind != .Void {
            strings.write_string(&sb, ": ")
            if is_result_record(ret) {
                for field, i in ret.structure.fields {
                    if i > 0 do strings.write_string(&sb, ", ")
                    strings.write_string(&sb, tts(field.type))
                }
            } else {
                strings.write_string(&sb, tts(fn.ret_ty))
            }
        }

        return strings.to_string(sb)
    }

    return "<unknown>"
}


is_float_literal :: proc(text: string) -> bool {
    for c in text {
        if c == '.' do return true
    }
    return false
}
