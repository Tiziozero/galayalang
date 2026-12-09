package main

import "core:path/filepath"
import "core:strings"
import "core:fmt"
import "core:mem"
import "core:os"
import "core:io"
import "core:flags"
VERSION :: 0.01;

current_file := ""
current_module_id := ModId(0);
// Resolves `import_path` (as written in source) to a canonical path
// relative to the process's working directory.
//
//   "./x.gala", "../x.gala"  -> relative to the importing file's directory
//   "x.gala", "lib/x.gala"   -> working directory, then the directory the
//                               compiler executable lives in (stdlib)
//   "/abs/x.gala"            -> used as is
//
// `importer_path` may be "" (top-level file from the command line), in
// which case only the working directory is considered.
resolve_import_path :: proc(importer_path: string, import_path: string) -> string {
    joined: string

    is_relative := strings.has_prefix(import_path, "./") ||
                   strings.has_prefix(import_path, "../")

    if filepath.is_abs(import_path) {
        joined = import_path
    } else if is_relative && len(importer_path) > 0 {
        importer_dir := filepath.dir(importer_path)
        joined, _ = filepath.join({importer_dir, import_path})
    } else {
        // plain path: working directory first
        joined = import_path

        // not the entry file, and not found in cwd: try next to the compiler
        if len(importer_path) > 0 && !os.exists(import_path) {
            exe_dir, eerr := os.get_executable_directory(context.allocator)
            if eerr == nil {
                candidate, _ := filepath.join({exe_dir, import_path})
                if os.exists(candidate) {
                    joined = candidate
                }
            }
        }
    }


    abs_path, abs_ok := filepath.abs(joined)
    if abs_ok != nil {
        abs_path = joined
    }

    cleaned, cerr := filepath.clean(abs_path)
    assert(cerr == .None)

    cwd, _ := os.get_working_directory(context.allocator)

    rel, rerr := filepath.rel(cwd, cleaned)
    if rerr != filepath.Relative_Error.None {
        // Can't be made relative (e.g. different drive on Windows)
        return cleaned
    }

    return rel
}

handle_file :: proc(from, file_name: string) -> string {
    resolved := resolve_import_path(from, file_name)
    // debugln("handling:", resolved)

    if _, ok := get_ctx().parsing[resolved]; ok {
        gala_panicf("Cyclical imports with file: \"%s\".", resolved)
    }
    if _, ok := get_ctx().modules[resolved]; ok {
        // Already fully parsed/resolved (e.g. two files import the same
        // dependency) — nothing more to do.
        return resolved
    }

    data, err := os.read_entire_file(resolved, context.allocator)
    if err != io.Error.None {
        gala_panic("Failed to read file:", resolved)
    }

    get_ctx().files[resolved] = string(data)
    get_ctx().parsing[resolved] = string(data)
    p := current_file;
    current_file = resolved;

    tokens := lex_file(data)
    ast := new(AST)
    ast^ = parse_tokens(resolved, tokens[:])
    mid := resolve_module_ast(ast, resolved)
    typecheck_module(ast, mid, resolved)
    // append(&get_ctx().units, ModuleUnit{ast = ast, mod = mid, file = resolved})
    get_ctx().mods[mid].ast = ast   // the module holds a copy; sync it

    get_ctx().modules[resolved] = mid
    delete_key(&get_ctx().parsing, resolved)
    current_file = p;
    return resolved
}


// ---------------------------------------------------------------------
// CLI
// ---------------------------------------------------------------------

print_usage :: proc() {
    gala_infof("Gala Version {}", VERSION)
    gala_infof("usage: galac <file.gala> [-c] [-S -emit-llvm | -emit-llvm] [-o <name>] [--dev|--release] [--abi sysv|win64] [-l <library>]...")
}


CliOptions :: struct {
    file:    string `args:"pos=0,required"`,
    program_name: string `args:"name=o"`,
    debug:   bool   `args:"name=debug"`,
    libs:    [dynamic]string `args:"name=l"`,
}
cli_options :: proc() ->CliOptions {
    opts: CliOptions
    debugln(os.args)
    flags.parse_or_exit(&opts, os.args[:])
    debugln(opts)
    return opts
}
BUILTIN_FILE :: "<builtin>"

// Synthetic source for the builtin types. Each type gets a line
// `name :: builtin` and a span pointing at it, so diagnostics that
// reference a builtin have a real file to print.
builtin_src: strings.Builder

builtin_span :: proc(name: string) -> Span {
    start := strings.builder_len(builtin_src)
    strings.write_string(&builtin_src, name)
    end := strings.builder_len(builtin_src)
    strings.write_string(&builtin_src, " :: builtin\n")

    // re-register every time: the builder may have reallocated, which
    // would leave the previously stored string dangling
    get_ctx().files[BUILTIN_FILE] = strings.to_string(builtin_src)

    return Span{start = start, end = end, file_name = BUILTIN_FILE}
}

new_builtin_type :: proc(ctx: ^Context, t: Type) {
    new_type(&ctx.base_mod, t, builtin_span(t.name))
}
main :: proc() {
    general_arena := mem.Dynamic_Arena{};
    mem.dynamic_arena_init(&general_arena, );
    defer mem.dynamic_arena_destroy(&general_arena)
    context.allocator = mem.dynamic_arena_allocator(&general_arena);
    ctx := Context {};
     context.user_ptr = &ctx;
    ctx.debug = false;
    ctx.backend = .C
    opts := cli_options()
    if opts.file == "" {
        print_usage()
        gala_panic("Need input file")
    }
    if opts.program_name != "" {
        ctx.program_name = opts.program_name
    } else {
        ctx.program_name = "main"
    }
    get_ctx().entry_file = resolve_import_path("", opts.file);
    if opts.debug do ctx.debug = true;

    ctx.base_mod = new_module_scope()

        ctx.base_mod = new_module_scope()
    builtin_src = strings.builder_make(context.allocator)

    // integer types
    new_builtin_type(&ctx, Type{name="i8",  kind=.Int_8})
    new_builtin_type(&ctx, Type{name="i16", kind=.Int16})
    new_builtin_type(&ctx, Type{name="i32", kind=.Int32})
    new_builtin_type(&ctx, Type{name="i64", kind=.Int64})

    new_builtin_type(&ctx, Type{name="u8",  kind=.UInt_8})
    new_builtin_type(&ctx, Type{name="u16", kind=.UInt16})
    new_builtin_type(&ctx, Type{name="u32", kind=.UInt32})
    new_builtin_type(&ctx, Type{name="u64", kind=.UInt64})

    new_builtin_type(&ctx, Type{name="f8",  kind=.Flt_8})
    new_builtin_type(&ctx, Type{name="f16", kind=.Flt16})
    new_builtin_type(&ctx, Type{name="f32", kind=.Flt32})
    new_builtin_type(&ctx, Type{name="f64", kind=.Flt64})
    new_builtin_type(&ctx, Type{name="void", kind=.Void})
    new_builtin_type(&ctx, Type{name="any",  kind=.Any})

    new_builtin_type(&ctx, Type{name="bool", kind=.Bool})
    new_builtin_type(&ctx, Type{name="byte", kind=.Byte})
    void_ty, _ := scope_find_type(&ctx.base_mod, "void")
    new_builtin_type(&ctx, Type{name="rawptr", kind=.Pointer, ptr=void_ty})
    new_builtin_type(&ctx, Type{name="string", kind=.String})

    // runtime type table layout. The compiler owns it (build_type_table in
    // lower.odin fills it, the C backend emits it). Keep the field order in
    // sync with the TI_* / TF_* constants in the backend
    i64_ty, _    := scope_find_type(&ctx.base_mod, "i64")
    string_ty, _ := scope_find_type(&ctx.base_mod, "string")

    // slice literals would live on this stack frame, so allocate the fields
    tf_fields := make([]Field, 3)
    tf_fields[0] = Field{"name",   string_ty}
    tf_fields[1] = Field{"typeid", i64_ty}
    tf_fields[2] = Field{"offset", i64_ty}
    new_builtin_type(&ctx, Type{name="TypeField", kind=.Struct, structure={fields=tf_fields}})
    type_field_ty, _ := scope_find_type(&ctx.base_mod, "TypeField")

    ti_fields := make([]Field, 6)
    ti_fields[0] = Field{"name",   string_ty}
    ti_fields[1] = Field{"kind",   i64_ty}
    ti_fields[2] = Field{"size",   i64_ty}
    ti_fields[3] = Field{"elem",   i64_ty}
    ti_fields[4] = Field{"count",  i64_ty}
    ti_fields[5] = Field{"fields", slice_from(type_field_ty)}
    new_builtin_type(&ctx, Type{name="TypeInfo", kind=.Struct, structure={fields=ti_fields}})

    handle_file("", get_ctx().entry_file);

    // big moment
    resolve_and_typecheck_generics();


    // lower_program :: proc(c: ^Context, units: []ModuleUnit) -> IRProgram
    units := make([dynamic]ModuleUnit, len(ctx.mods))
    for m, i in ctx.mods {
        units[i].ast = m.ast
        units[i].file = m.path
        units[i].mod = ModId(i)
    }

    program_ir := lower_program(&ctx, units[:])
    cfile := fmt.aprintf("%s.c", ctx.program_name)
    emit_c(program_ir, cfile)
    // if get_ctx().debug do dump_program(program_ir)

    cmd := make([dynamic]string)
    append(&cmd, "clang", "-o", ctx.program_name, cfile, "-lm")
    for lib in opts.libs {
        append(&cmd, lib)
    }

    ps, stdout, stderr, err := os.process_exec({command=cmd[:]}, context.allocator)
    // ps, stdout, stderr, err := os.process_exec({command=[]string{"clang", "-o", ctx.program_name, cfile }}, context.allocator)
    if ps.exit_code != 0 || err != nil {
        fmt.println(cmd[:])
        fmt.println(stdout)
        fmt.println(string(stderr))
        fmt.println(err)
        gala_panicf("Failed to compile file \"{}\".", cfile)
    }

    if get_ctx().debug do print_loc()
    debugln("Finished compiling");
}
