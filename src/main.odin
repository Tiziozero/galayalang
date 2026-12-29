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

// OPUS-5.6: the path a file's module goes by: the first one it was reached
// through. Importing a file again is allowed, straight or through a forward, and
// must find the module that is already loaded. The path alone can't tell: on
// Windows "core/fmt.gala" and "Core/fmt.gala" are one file (so are two routes
// through a folder link), and loading it twice makes every name in it a duplicate.
// So files are matched by the name the system reports for the opened file.
module_path :: proc(resolved: string) -> string {
    ctx := get_ctx()
    if known, ok := ctx.module_paths[resolved]; ok do return known

    path := resolved
    if file, open_err := os.open(resolved); open_err == nil {
        defer os.close(file)
        if info, err := os.fstat(file, context.allocator); err == nil && info.fullpath != "" {
            if first, loaded := ctx.module_files[info.fullpath]; loaded {
                path = first
            } else {
                ctx.module_files[info.fullpath] = resolved
            }
        }
    } // a file that can't be opened is reported by handle_file
    ctx.module_paths[resolved] = path
    return path
}

handle_file :: proc(from, file_name: string) -> string {
    resolved := module_path(resolve_import_path(from, file_name)) // OPUS-5.6: + module_path
    // debugln("handling:", resolved)

    if _, ok := get_ctx().parsing[resolved]; ok {
        gala_panicf("Cyclical imports with file: \"%s\".", resolved)
    }
    if _, ok := get_ctx().modules[resolved]; ok {
        // Already fully parsed/resolved (e.g. two files import the same
        // dependency) — nothing more to do.
        return resolved
    }

    // OPUS-5.5: `galac check` reads unsaved editor text for open files
    data, from_editor := lsp_overlay_text(resolved) // OPUS-5.5
    if !from_editor { // OPUS-5.5: the disk read below only when the editor has no text for it
        err: os.Error
        data, err = os.read_entire_file(resolved, context.allocator)
        if err != io.Error.None {
            gala_panic("Failed to read file:", resolved)
        }
    }

    get_ctx().files[resolved] = string(data)
    get_ctx().parsing[resolved] = string(data)
    p := current_file;
    current_file = resolved;

    // ASTRA-6.2 A recovered file is diagnostic-only. Never resolve a partial AST.
    before := get_ctx().source_errors
    tokens := lex_file(data)
    // ASTRA-6.2 Editor checks continue with the entries accepted by the parser.
    if !lsp_checking && get_ctx().source_errors != before do gala_exit(1)
    ast := new(AST)
    ast^ = parse_tokens(resolved, tokens[:])
    lsp_note_ast(resolved, ast) // OPUS-5.5: the language server's outline and import links read it
    // ASTRA-6.2 Editor checks continue with the entries accepted by the parser.
    if !lsp_checking && get_ctx().source_errors != before do gala_exit(1)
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
    gala_infof("usage: galac build <file.gala> [options]")
    gala_infof("       galac run <file.gala> [options] [-- program arguments]")
    gala_infof("       galac clean     empty .gala_build in the current directory")
    gala_infof("       galac lsp       run the language server (editors start this, see LSP.md)") // OPUS-5.5
    gala_infof("       galac check <file.gala>  check a file and print what the language server needs as JSON") // OPUS-5.5
    gala_infof("C, object, assembly and LLVM outputs default to .gala_build unless -o is set.")
    gala_infof("")
    gala_infof("output kind (pick at most one):")
    gala_infof("  (default)            compile and link an executable")
    gala_infof("  -c                   compile to an object file, do not link")
    gala_infof("  -S                   emit assembly")
    gala_infof("  -emit-llvm           with -c (or alone): LLVM bitcode (.bc); with -S: LLVM IR (.ll)")
    gala_infof("  -emit-c              stop after generating the C file")
    gala_infof("  -shared              link a shared library (.so / .dylib / .dll)")
    gala_infof("  -static              create a static library (.a / .lib)")
    gala_infof("")
    gala_infof("general:")
    gala_infof("  -o:<path>            output path (default derived from the input file name)")
    gala_infof("  -release             optimise (-O2, no debug info unless -g)")
    gala_infof("  -O0 -O1 -O2 -O3 -Os  explicit optimisation level, overrides the default")
    gala_infof("  -g                   emit .gala source locations and debug info (default in dev builds)")
    gala_infof("  -fPIC                position independent code for -c (always on for -shared/-static)")
    gala_infof("  -target:<triple>     linux, windows, or a 64-bit Clang target triple")
    gala_infof("  -abi:sysv|win64      validate target ABI (sysv or win64)")
    gala_infof("  -cc:<compiler>       C compiler to use (default: auto-detect clang / gcc)")
    gala_infof("")
    gala_infof("linking:")
    gala_infof("  -l:<library>         link a library (a bare name becomes -l<name>; anything with a '.' or '/' is passed as is)")
    gala_infof("  -L:<dir>             add a library search directory")
    gala_infof("  -Xcc:<arg>           pass an extra argument to the C compiler (repeatable)")
    gala_infof("  -Xlinker:<arg>       pass an extra argument to the linker (repeatable)")
    gala_infof("")
    gala_infof("misc:")
    gala_infof("  -keep-c              keep the generated C file")
    gala_infof("  -v                   print the commands that are run")
    gala_infof("  -debug               compiler debug output")
    gala_infof("  -version             print the version and exit")
    gala_infof("  -help                print the generated flag help and exit")
}


CliOptions :: struct {
    file:         string `args:"pos=0" usage:"Input .gala file."`,

    // output kind
    compile_only: bool   `args:"name=c" usage:"Compile to an object file, do not link."`,
    asm_out:      bool   `args:"name=S" usage:"Emit assembly."`,
    emit_llvm:    bool   `args:"name=emit-llvm" usage:"Emit LLVM bitcode (with -c) or IR (with -S)."`,
    emit_c:       bool   `args:"name=emit-c" usage:"Stop after generating the C file."`,
    shared:       bool   `args:"name=shared" usage:"Link a shared library."`,
    static_lib:   bool   `args:"name=static" usage:"Create a static library."`,

    // general
    output:       string `args:"name=o" usage:"Output path."`,
    release:      bool   `args:"name=release" usage:"Optimised build."`,
    opt_0:        bool   `args:"name=O0" usage:"No optimisation."`,
    opt_1:        bool   `args:"name=O1" usage:"Optimisation level 1."`,
    opt_2:        bool   `args:"name=O2" usage:"Optimisation level 2."`,
    opt_3:        bool   `args:"name=O3" usage:"Optimisation level 3."`,
    opt_s:        bool   `args:"name=Os" usage:"Optimise for size."`,
    debug_info:   bool   `args:"name=g" usage:"Emit debug info."`,
    pic:          bool   `args:"name=fPIC" usage:"Position independent code."`,
    target:       string `args:"name=target" usage:"Target triple."`,
    abi:          string `args:"name=abi" usage:"sysv or win64."`,
    cc:           string `args:"name=cc" usage:"C compiler to use."`,

    // linking
    libs:         [dynamic]string `args:"name=l" usage:"Library to link."`,
    lib_dirs:     [dynamic]string `args:"name=L" usage:"Library search directory."`,
    cc_args:      [dynamic]string `args:"name=Xcc" usage:"Extra C compiler argument."`,
    linker_args:  [dynamic]string `args:"name=Xlinker" usage:"Extra linker argument."`,

    // misc
    keep_c:       bool   `args:"name=keep-c" usage:"Keep the generated C file."`,
    verbose:      bool   `args:"name=v" usage:"Print the commands that are run."`,
    debug:        bool   `args:"name=debug" usage:"Compiler debug output."`,
    version:      bool   `args:"name=version" usage:"Print the version."`,
}

cli_options :: proc(args: []string) -> CliOptions {
    opts: CliOptions
    // Odin style: `-o:name`, `-l:m -l:SDL2`, `-emit-llvm`. `-help` is
    // handled by core:flags itself (the name is reserved).
    flags.parse_or_exit(&opts, args)
    return opts
}

// ---------------------------------------------------------------------
// Output kinds / paths
// ---------------------------------------------------------------------

Output_Kind :: enum {
    Executable,
    Object,
    Assembly,
    LLVM_IR,
    LLVM_BC,
    C_Source,
    Shared,
    Static,
}

Target_OS :: enum { Linux, Darwin, Windows }

// ASTRA 6.2 FIX: source directives must use the requested target OS.
compilation_target_os: Target_OS
// ASTRA-6.2 The word follows the selected ABI. Gala currently supports 64-bit layouts.
compilation_word_bytes: int

target_unsigned_word :: proc() -> string {
    switch compilation_word_bytes {
    case 4: return "u32"
    case 8: return "u64"
    }
    panic("unsupported target pointer width")
}

host_target_os :: proc() -> Target_OS {
    when ODIN_OS == .Windows {
        return .Windows
    } else when ODIN_OS == .Darwin {
        return .Darwin
    } else {
        return .Linux
    }
}

// Best effort guess of the OS a target triple is for. Empty = host.
target_os_of :: proc(triple: string) -> Target_OS {
    if triple == "" do return host_target_os()
    if strings.contains(triple, "windows") || strings.contains(triple, "mingw") || strings.contains(triple, "msvc") {
        return .Windows
    }
    if strings.contains(triple, "apple") || strings.contains(triple, "darwin") || strings.contains(triple, "macos") {
        return .Darwin
    }
    if strings.contains(triple, "linux") do return .Linux
    gala_panic("Unsupported target OS:", triple)
}

pick_output_kind :: proc(o: CliOptions) -> Output_Kind {
    modes := 0
    if o.compile_only do modes += 1
    if o.asm_out      do modes += 1
    if o.emit_c       do modes += 1
    if o.shared       do modes += 1
    if o.static_lib   do modes += 1
    if modes > 1 {
        gala_panic("Only one of -c, -S, -emit-c, -shared and -static can be used at a time.")
    }
    if o.emit_llvm && (o.emit_c || o.shared || o.static_lib) {
        gala_panic("-emit-llvm can only be combined with -c or -S.")
    }

    switch {
    case o.emit_c:       return .C_Source
    case o.shared:       return .Shared
    case o.static_lib:   return .Static
    case o.asm_out:      return .LLVM_IR if o.emit_llvm else .Assembly
    case o.compile_only: return .LLVM_BC if o.emit_llvm else .Object
    case o.emit_llvm:    return .LLVM_BC
    }
    return .Executable
}

strip_ext :: proc(path: string) -> string {
    return path[:len(path) - len(filepath.ext(path))]
}

// `libfoo.so` for base "foo" / "dir/foo"
lib_file_name :: proc(base, ext: string, with_prefix: bool) -> string {
    dir  := filepath.dir(base)
    name := filepath.base(base)
    if with_prefix do name = strings.concatenate({"lib", name})
    name = strings.concatenate({name, ext})
    if dir == "." || dir == "" do return name
    joined, _ := filepath.join({dir, name})
    return joined
}

default_output_path :: proc(base: string, kind: Output_Kind, tos: Target_OS) -> string {
    win := tos == .Windows
    switch kind {
    case .Executable:
        return strings.concatenate({base, ".exe"}) if win else base
    case .Object:
        return strings.concatenate({base, ".obj" if win else ".o"})
    case .Assembly:
        return strings.concatenate({base, ".s"})
    case .LLVM_IR:
        return strings.concatenate({base, ".ll"})
    case .LLVM_BC:
        return strings.concatenate({base, ".bc"})
    case .C_Source:
        return strings.concatenate({base, ".c"})
    case .Shared:
        switch tos {
        case .Windows: return lib_file_name(base, ".dll",   false)
        case .Darwin:  return lib_file_name(base, ".dylib", true)
        case .Linux:   return lib_file_name(base, ".so",    true)
        }
    case .Static:
        if win do return lib_file_name(base, ".lib", false)
        return lib_file_name(base, ".a", true)
    }
    return base
}

// ---------------------------------------------------------------------
// C compiler driver
// ---------------------------------------------------------------------

opt_flag :: proc(o: CliOptions) -> string {
    switch {
    case o.opt_0: return "-O0"
    case o.opt_1: return "-O1"
    case o.opt_2: return "-O2"
    case o.opt_3: return "-O3"
    case o.opt_s: return "-Os"
    }
    return "-O2" if o.release else "-O0"
}

// target, optimisation, debug info and user supplied -Xcc args
append_common_flags :: proc(cmd: ^[dynamic]string, o: CliOptions) {
    if o.target != "" {
        append(cmd, "-target", o.target)
    }
    append(cmd, "-std=gnu11", opt_flag(o))
    // OPUS-5.6: Gala may read memory through a cast pointer, and integers wrap.
    // C leaves both undefined, so -O2 could give a different answer than -O0.
    append(cmd, "-fno-strict-aliasing", "-fwrapv")
    // Generated C now lives one directory below project headers.
    append(cmd, "-iquote", ".")
    if o.debug_info || !o.release {
        append(cmd, "-g")
    }
    for a in o.cc_args {
        append(cmd, a)
    }
}

// ASTRA 6.2 FIX: distinguish the target ABI from the compiler executable name.
compiler_is_msvc :: proc(tool: string, o: CliOptions) -> (bool, bool) {
    cmd := make([dynamic]string)
    append(&cmd, tool)
    if o.target != "" do append(&cmd, "-target", o.target)
    for a in o.cc_args do append(&cmd, a)
    append(&cmd, "-dumpmachine")
    ps, stdout, stderr, err := os.process_exec({command = cmd[:]}, context.allocator)
    if err != nil || ps.exit_code != 0 {
        fmt.eprintln("warning: could not determine compiler target:", tool, err, string(stderr)) // OPUS-5.5: stderr, `warning:` like other diagnostics
        return false, false
    }
    triple := strings.trim_space(string(stdout))
    if triple == "" do return false, false
    if o.verbose do fmt.println("Compiler target:", triple)
    return strings.contains(triple, "msvc"), true
}

// ASTRA 6.2 FIX: translate logical library names for the actual target ABI.
// Empty result means the library is already provided by the default CRT.
lib_arg :: proc(lib: string, msvc: bool = false) -> string {
    if lib == "m" || lib == "-lm" {
        return "" if msvc else "-lm"
    }

    if strings.has_prefix(lib, "-") || strings.contains_any(lib, "/\\") {
        return lib
    }

    if msvc && strings.has_suffix(lib, ".lib") {
        return strings.concatenate({"-l", lib[:len(lib) - len(".lib")]})
    }

    if strings.contains_any(lib, ".") {
        return lib
    }

    return strings.concatenate({"-l", lib})
}

append_link_inputs :: proc(cmd: ^[dynamic]string, o: CliOptions, msvc: bool) {
    for d in o.lib_dirs {
        append(cmd, strings.concatenate({"-L", d}))
    }
    for lib in o.libs {
        arg := lib_arg(lib, msvc)
        if arg != "" do append(cmd, arg)
    }
    if !msvc do append(cmd, "-lm")
    for a in o.linker_args {
        append(cmd, "-Xlinker", a)
    }
}

// ASTRA 6.2 FIX: rebuild linker arguments for each fallback compiler.
run_link_build :: proc(base: []string, tools: []string, o: CliOptions) {
    for tool in tools {
        msvc, ok := compiler_is_msvc(tool, o)
        if !ok do continue
        cmd := make([dynamic]string)
        append(&cmd, ..base)
        cmd[0] = tool
        append_link_inputs(&cmd, o, msvc)
        if try_cmd(cmd[:], o.verbose) do return
    }
    gala_panic("Failed to compile/link generated C with available tools. See diagnostics above.")
}

// ASTRA 6.2 FIX: distinguish missing tools from failed compilation/linking.
try_cmd :: proc(cmd: []string, verbose: bool) -> bool {
    if verbose do fmt.println(cmd)
    ps, stdout, stderr, err := os.process_exec({command = cmd}, context.allocator)
    if err != nil {
        fmt.eprintln("warning: could not launch tool:", cmd[0], err) // OPUS-5.5: stderr; the next tool is tried
        return false
    }
    if ps.exit_code != 0 {
        // OPUS-5.5: on stderr with a `warning:` prefix (the next tool is tried;
        // gala_panic reports the final failure)
        fmt.eprintln("warning: tool failed:", cmd[0], "exit code:", ps.exit_code)
        fmt.eprintln("command:", cmd)
        if len(stdout) > 0 do fmt.eprintln(string(stdout))
        if len(stderr) > 0 do fmt.eprintln(string(stderr))
        return false
    }
    // Do not (yes instead, warnings show up and that's annoying) hide compiler warnings in non-verbose builds.
    if verbose && len(stderr) > 0 do fmt.println(string(stderr))
    if verbose && len(stdout) > 0 do fmt.println(string(stdout))
    return true
}

// ASTRA 6.2 FIX: discover GNU-style drivers, not MSVC cl.exe/clang-cl.
// Explicit triples require Clang's -target interface. Native builds may use GCC.
find_tools :: proc(names: []string, verbose: bool) -> [dynamic]string {
    found: [dynamic]string
    for name in names {
        ps, _, _, err := os.process_exec({command = {name, "--version"}}, context.allocator)
        if err == nil && ps.exit_code == 0 {
            append(&found, name)
            if verbose do fmt.println("Found tool:", name)
        } else if verbose {
            fmt.println("Unavailable tool:", name, err)
        }
    }
    return found
}

// ASTRA 6.2 FIX: try available drivers against the actual build, so a driver
// without the required headers, linker or SDK is not mistaken for a working one.
run_build :: proc(cmd: []string, tools: []string, verbose: bool, stage: string) {
    for tool in tools {
        cmd[0] = tool
        if try_cmd(cmd, verbose) do return
    }
    gala_panic("Failed to", stage, "with available tools. See diagnostics above.")
}

// Object files don't link anything, so remember which libraries the final
// link will need. Written next to the object as `<obj>.links`.
write_links_file :: proc(out_path: string, o: CliOptions) {
    sb := strings.builder_make(context.allocator)
    for lib in o.libs {
        // ASTRA 6.2 FIX: preserve logical dependencies for later linking.
        strings.write_string(&sb, lib)
        strings.write_string(&sb, "\n")
    }
    path := strings.concatenate({out_path, ".links"})
    if err := os.write_entire_file(path, transmute([]byte)strings.to_string(sb)); err != nil {
        gala_panic("Failed to write library dependencies:", path, err)
    }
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
    id := new_type(&ctx.base_mod, t, builtin_span(t.name))
    intern_register(id) // OPUS-5.6
}
GALA_BUILD_DIR :: ".gala_build"

ensure_build_dir :: proc() {
    if !os.exists(GALA_BUILD_DIR) {
        if err := os.make_directory(GALA_BUILD_DIR); err != nil && !os.exists(GALA_BUILD_DIR) {
            gala_panic("Cannot create .gala_build:", err)
        }
    }
    info, err := os.lstat(GALA_BUILD_DIR, context.allocator)
    if err != nil do gala_panic("Cannot inspect .gala_build:", err)
    if info.type != .Directory do gala_panic(".gala_build must be a directory, not a file or symlink")
}

clean_build_dir :: proc() {
    ensure_build_dir()
    entries, err := os.read_directory_by_path(GALA_BUILD_DIR, -1, context.allocator)
    if err != nil do gala_panic("Cannot read .gala_build:", err)
    for entry in entries {
        if entry.name == "." || entry.name == ".." do continue
        path, _ := filepath.join({GALA_BUILD_DIR, entry.name})
        if remove_err := os.remove_all(path); remove_err != nil {
            gala_panic("Cannot remove build entry:", path, remove_err)
        }
    }
}

// OPUS-5.5: the base scope and builtin types, moved out of main so
// `galac check` (the language server) sets up exactly the same ones.
register_builtin_types :: proc(ctx: ^Context) { // OPUS-5.5: body moved unchanged from main (&ctx -> ctx)
    // ASTRA 6.2 FIX: initialise the base scope only once.
    ctx.base_mod = new_module_scope()
    builtin_src = strings.builder_make(context.allocator)

    // integer types
    new_builtin_type(ctx, Type{name="i8",  kind=.Int_8})
    new_builtin_type(ctx, Type{name="i16", kind=.Int16})
    new_builtin_type(ctx, Type{name="i32", kind=.Int32})
    new_builtin_type(ctx, Type{name="i64", kind=.Int64})

    new_builtin_type(ctx, Type{name="u8",  kind=.UInt_8})
    new_builtin_type(ctx, Type{name="u16", kind=.UInt16})
    new_builtin_type(ctx, Type{name="u32", kind=.UInt32})
    new_builtin_type(ctx, Type{name="u64", kind=.UInt64})

    // OPUS-5.5: f8 and f16 removed for now; they were never lowered to C
    new_builtin_type(ctx, Type{name="f32", kind=.Flt32})
    new_builtin_type(ctx, Type{name="f64", kind=.Flt64})
    new_builtin_type(ctx, Type{name="void", kind=.Void})
    new_builtin_type(ctx, Type{name="any",  kind=.Any})

    new_builtin_type(ctx, Type{name="bool", kind=.Bool})
    new_builtin_type(ctx, Type{name="byte", kind=.Byte})
    void_ty, _ := scope_find_type(&ctx.base_mod, "void")
    new_builtin_type(ctx, Type{name="rawptr", kind=.Pointer, ptr=void_ty})
    new_builtin_type(ctx, Type{name="string", kind=.String})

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
    new_builtin_type(ctx, Type{name="TypeField", kind=.Struct, structure={fields=tf_fields}})
    type_field_ty, _ := scope_find_type(&ctx.base_mod, "TypeField")

    // OPUS-5.5: TypeInfo.kind is the built-in enum TypeKind (base i64, so the
    // table layout is unchanged). Its members come from TypeInfoKind in
    // lower.odin, so the two can't drift apart: TypeKind.Int, .String, ...
    kind_variants := make([]EnumVariant, len(TypeInfoKind))
    for k, index in TypeInfoKind {
        kind_variants[index] = EnumVariant{name = fmt.aprintf("%v", k), value = i64(k)}
    }
    kind_ty := Type{name = "TypeKind", kind = .Enum}
    kind_ty.enumeration = {is_anonymous = false, base = i64_ty, variants = kind_variants}
    new_builtin_type(ctx, kind_ty)
    type_kind_ty, _ := scope_find_type(&ctx.base_mod, "TypeKind")

    ti_fields := make([]Field, 6)
    ti_fields[0] = Field{"name",   string_ty}
    ti_fields[1] = Field{"kind",   type_kind_ty} // OPUS-5.5: was i64
    ti_fields[2] = Field{"size",   i64_ty}
    ti_fields[3] = Field{"elem",   i64_ty}
    ti_fields[4] = Field{"count",  i64_ty}
    ti_fields[5] = Field{"fields", slice_from(type_field_ty)}
    new_builtin_type(ctx, Type{name="TypeInfo", kind=.Struct, structure={fields=ti_fields}})
}

// ASTRA-6.2 Select the unsigned word type from the target pointer width.
main :: proc() {
    // OPUS-5.5: `galac lsp` is a long-running server with its own memory
    // handling, so it starts before the compiler's arena is set up
    if len(os.args) == 2 && os.args[1] == "lsp" {
        lsp_server_main()
        return
    }
    general_arena := mem.Dynamic_Arena{};
    mem.dynamic_arena_init(&general_arena, );
    defer mem.dynamic_arena_destroy(&general_arena)
    context.allocator = mem.dynamic_arena_allocator(&general_arena);
    ctx := Context {};
     context.user_ptr = &ctx;
    ctx.debug = false;
    ctx.backend = .C
    if len(os.args) == 2 && os.args[1] == "clean" {
        clean_build_dir()
        return
    }
    // OPUS-5.5: `galac check <file> [-overlay:<json>]`, run by the language server
    if len(os.args) >= 2 && os.args[1] == "check" {
        lsp_check_main(&ctx)
        return
    }
    // ASTRA-6.2 Keep the checker and editor protocol on their original argv.
    if len(os.args) < 2 {
        print_usage()
        os.exit(1)
    }
    command := os.args[1]
    switch command {
    case "-help", "--help", "help":
        print_usage()
        return
    case "-version", "--version":
        gala_infof("Gala Version {}", VERSION)
        return
    case "build", "run":
    case:
        gala_panic("Expected galac build, run, check, lsp or clean. Got:", command)
    }

    // core:flags skips argv[0]. Here that slot holds the subcommand.
    compiler_args := os.args[1:]
    program_args: []string
    if command == "run" {
        for arg, i in compiler_args {
            if arg == "--" {
                program_args = compiler_args[i+1:]
                compiler_args = compiler_args[:i]
                break
            }
        }
    }
    opts := cli_options(compiler_args)

    if opts.version {
        gala_infof("Gala Version {}", VERSION)
        return
    }
    if opts.file == "" {
        print_usage()
        gala_panic("Need input file")
    }
    if opts.abi != "" && opts.abi != "sysv" && opts.abi != "win64" {
        gala_panic("Unknown ABI (expected sysv or win64):", opts.abi)
    }
    // ASTRA 6.2 FIX: convenient OS aliases; layout currently assumes 64-bit.
    switch opts.target {
    case "linux":
        opts.target = "" if host_target_os() == .Linux else "x86_64-linux-gnu"
    case "windows":
        opts.target = "" if host_target_os() == .Windows else "x86_64-w64-windows-gnu"
    }
    if opts.target != "" && !strings.has_prefix(opts.target, "x86_64-") && !strings.has_prefix(opts.target, "aarch64-") {
        gala_panic("Unsupported target architecture (expected x86_64 or aarch64):", opts.target)
    }

    compilation_word_bytes = size_of(uintptr) if opts.target == "" else 8
    if compilation_word_bytes != 8 || strings.contains(opts.target, "ilp32") || strings.contains(opts.target, "x32") {
        gala_panic("Gala currently requires a 64-bit pointer ABI.")
    }
    kind := pick_output_kind(opts)
    if command == "run" && kind != .Executable {
        gala_panic("galac run requires executable output. Use galac build for other output kinds.")
    }
    tos  := target_os_of(opts.target)
    compilation_target_os = tos
    if opts.abi != "" && opts.abi != ("win64" if tos == .Windows else "sysv") {
        gala_panic("ABI does not match target OS:", opts.abi)
    }
    if opts.abi != "" && strings.has_prefix(opts.target, "aarch64-") {
        gala_panic("Explicit sysv/win64 ABI is only supported for x86_64 targets.")
    }

    // ASTRA 6.2 FIX: fail early if no suitable compiler/archiver is installed.
    compilers, archivers: [dynamic]string
    if kind != .C_Source {
        if opts.cc != "" {
            compilers = find_tools({opts.cc}, opts.verbose)
        } else if opts.target != "" || opts.emit_llvm {
            compilers = find_tools({"clang"}, opts.verbose)
        } else {
            compilers = find_tools({"clang", "gcc"}, opts.verbose)
        }
        if len(compilers) == 0 {
            if opts.cc != "" do gala_panic("Requested C compiler unavailable:", opts.cc)
            if opts.target != "" || opts.emit_llvm do gala_panic("Clang required. Install LLVM/Clang and add it to PATH.")
            gala_panic("No C compiler found. Install Clang or GCC and add it to PATH.")
        }
        if kind == .Static {
            if opts.target != "" || tos == .Windows {
                archivers = find_tools({"llvm-ar"}, opts.verbose)
            } else {
                archivers = find_tools({"llvm-ar", "ar"}, opts.verbose)
            }
            if len(archivers) == 0 do gala_panic("No suitable archiver found. Install llvm-ar (LLVM).")
        }
    }

    // base name: the -o path without its extension, otherwise the input
    // file's name. Keep output directories out of intermediate filenames.
    if opts.output != "" {
        ctx.program_name = strip_ext(opts.output)
    } else {
        ctx.program_name = filepath.stem(opts.file)
    }
    if ctx.program_name == "" {
        ctx.program_name = "main"
    }

    ensure_build_dir()
    build_base, _ := filepath.join({GALA_BUILD_DIR, filepath.base(ctx.program_name)})
    out_path := opts.output
    if out_path == "" {
        base := ctx.program_name if kind == .Executable || kind == .Shared || kind == .Static else build_base
        if command == "run" do base = build_base
        out_path = default_output_path(base, kind, tos)
    }

    get_ctx().entry_file = resolve_import_path("", opts.file);
    if opts.debug do ctx.debug = true;

    register_builtin_types(&ctx) // OPUS-5.5: moved into its own procedure

    handle_file("", get_ctx().entry_file);

    // ASTRA 6.2 FIX: include @link directives from all parsed modules.
    append(&opts.libs, ..ctx.links[:])

    // big moment
    resolve_and_typecheck_generics();
    check_exports() // OPUS-5.5: export rules need every module, so they run here
    if kind == .Executable do check_has_main() // OPUS-5.6


    // lower_program :: proc(c: ^Context, units: []ModuleUnit) -> IRProgram
    units := make([dynamic]ModuleUnit, len(ctx.mods))
    for m, i in ctx.mods {
        units[i].ast = m.ast
        units[i].file = m.path
        units[i].mod = ModId(i)
    }

    program_ir := lower_program(&ctx, units[:])

    // -emit-c writes the C file straight to the output path, everything
    // else goes through an intermediate `<base>.c`
    cfile := out_path if kind == .C_Source else fmt.aprintf("%s.c", build_base)
    // ASTRA 6.2 FIX: never use the final output as the intermediate C file.
    if kind != .C_Source && cfile == out_path {
        cfile = strings.concatenate({out_path, ".gala.c"})
    }
    if kind != .C_Source {
        for n := 1; os.exists(cfile) || cfile == out_path; n += 1 {
            cfile = fmt.aprintf("%s.gala.%d.c", build_base, n)
        }
    }
    emit_c(program_ir, cfile, opts.debug_info || !opts.release)
    // if get_ctx().debug do dump_program(program_ir)

    cc := "" // run_build supplies the selected driver

    switch kind {
    case .C_Source:
        // nothing left to do

    case .Executable, .Shared:
        cmd := make([dynamic]string)
        append(&cmd, cc)
        append_common_flags(&cmd, opts)
        if kind == .Shared {
            append(&cmd, "-dynamiclib" if tos == .Darwin else "-shared")
            if tos != .Windows do append(&cmd, "-fPIC")
        }
        append(&cmd, "-o", out_path, cfile)
        run_link_build(cmd[:], compilers[:], opts)

    case .Object, .Assembly, .LLVM_IR, .LLVM_BC:
        cmd := make([dynamic]string)
        append(&cmd, cc)
        append_common_flags(&cmd, opts)
        switch kind {
        case .Object:
            append(&cmd, "-c")
            if opts.pic && tos != .Windows do append(&cmd, "-fPIC")
        case .Assembly:
            append(&cmd, "-S")
        case .LLVM_IR:
            append(&cmd, "-S", "-emit-llvm")
        case .LLVM_BC:
            append(&cmd, "-c", "-emit-llvm")
        case .Executable, .C_Source, .Shared, .Static:
        }
        append(&cmd, "-o", out_path, cfile)
        run_build(cmd[:], compilers[:], opts.verbose, "compile/link generated C")

        if kind == .Object do write_links_file(out_path, opts)

    case .Static:
        obj_file := strings.concatenate({build_base, ".obj" if tos == .Windows else ".o"})

        for n := 1; obj_file == out_path || os.exists(obj_file); n += 1 {
            obj_file = fmt.aprintf("%s.gala.%d%s", build_base, n, ".obj" if tos == .Windows else ".o")
        }
        cmd := make([dynamic]string)
        append(&cmd, cc)
        append_common_flags(&cmd, opts)
        append(&cmd, "-c")
        if tos != .Windows do append(&cmd, "-fPIC")
        append(&cmd, "-o", obj_file, cfile)
        run_build(cmd[:], compilers[:], opts.verbose, "compile/link generated C")

        ar := make([dynamic]string)
        append(&ar, "")
        append(&ar, "rcs", out_path, obj_file)
        run_build(ar[:], archivers[:], opts.verbose, "create static library")

        _ = os.remove(obj_file)
        write_links_file(out_path, opts)
    }

    // the C file is only an intermediate unless asked for. (If a command
    // above fails we panic before this point, so it stays around to debug.)
    if kind != .C_Source && !opts.keep_c {
        // ASTRA 6.2 FIX: honour -keep-c after a successful build.
        if err := os.remove(cfile); err != nil {
            fmt.eprintln("warning: could not remove intermediate C file:", cfile, err) // OPUS-5.5: stderr, lower-case like other diagnostics
        }
    }

    if get_ctx().debug do print_loc()
    debugln("Finished compiling");
    if command == "run" {
        // ASTRA-6.2 Launch the linked file directly and inherit the caller's terminal.
        exe, path_err := filepath.abs(out_path)
        if path_err != nil do gala_panic("Cannot resolve executable:", out_path, path_err)
        argv := make([dynamic]string)
        append(&argv, exe)
        append(&argv, ..program_args)
        child, start_err := os.process_start({
            command = argv[:], stdin = os.stdin, stdout = os.stdout, stderr = os.stderr,
        })
        if start_err != nil do gala_panic("Cannot run executable:", exe, start_err)
        state, wait_err := os.process_wait(child)
        if wait_err != nil do gala_panic("Cannot wait for executable:", exe, wait_err)
        os.exit(state.exit_code)
    }
}
