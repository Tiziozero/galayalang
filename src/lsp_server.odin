package main

// OPUS-5.5: new file. `galac lsp`: a language server for Gala.
//
// An editor starts this process and talks to it over stdin/stdout using the
// Language Server Protocol (JSON messages, each after a `Content-Length`
// header). The editor sends the text of open files as they change, and asks
// questions such as "what is under the cursor?"; the server answers and
// sends errors back on its own.
//
// It does not understand Gala itself. To check a file it runs this same
// executable as `galac check <file>` (lsp_check.odin), which uses the
// compiler's own lexer, parser, resolver and type checker and prints the
// results as JSON. The server keeps the last result for each open file and
// answers questions from it. So rebuilding galac updates the language server
// too: there is no second copy of the language to keep in step.
//
// A check runs when a file is opened or saved, and a short pause after
// typing stops (CHECK_DELAY), so it doesn't run on every key press.

import "core:bufio"
import "core:encoding/json"
import "core:fmt"
import "core:io"
import "core:mem/virtual"
import "core:os"
import "core:path/filepath"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"

CHECK_DELAY :: 250 * time.Millisecond

// ---------------------------------------------------------------------------
// Protocol types (only the fields used)
// ---------------------------------------------------------------------------

@(private="file") Location :: struct {
    uri:   string   `json:"uri"`,
    range: LspRange `json:"range"`,
}
@(private="file") MarkupContent :: struct {
    kind:  string `json:"kind"`,
    value: string `json:"value"`,
}
@(private="file") Hover :: struct {
    contents: MarkupContent `json:"contents"`,
    range:    LspRange      `json:"range"`,
}
@(private="file") RelatedInfo :: struct {
    location: Location `json:"location"`,
    message:  string   `json:"message"`,
}
@(private="file") Diagnostic :: struct {
    range:              LspRange      `json:"range"`,
    severity:           int           `json:"severity"`,
    source:             string        `json:"source"`,
    message:            string        `json:"message"`,
    relatedInformation: []RelatedInfo `json:"relatedInformation"`,
}
@(private="file") PublishDiagnostics :: struct {
    uri:         string       `json:"uri"`,
    diagnostics: []Diagnostic `json:"diagnostics"`,
}
@(private="file") DocumentSymbol :: struct {
    name:           string           `json:"name"`,
    kind:           int              `json:"kind"`,
    range:          LspRange         `json:"range"`,
    selectionRange: LspRange         `json:"selectionRange"`,
    children:       []DocumentSymbol `json:"children"`,
}
@(private="file") CompletionItem :: struct {
    label:         string `json:"label"`,
    kind:          int    `json:"kind"`,
    detail:        string `json:"detail,omitempty"`,
    documentation: string `json:"documentation,omitempty"`,
}
@(private="file") DocumentHighlight :: struct {
    range: LspRange `json:"range"`,
    kind:  int      `json:"kind"`,
}

// numbers the protocol gives each kind of symbol and completion
@(private="file") SymbolKind :: enum int { Class = 5, Field = 8, Enum = 10, Function = 12, Variable = 13, Constant = 14, Struct = 23, EnumMember = 22, TypeParameter = 26 }
@(private="file") CompletionKind :: enum int { Function = 3, Field = 5, Variable = 6, Class = 7, Enum = 13, Keyword = 14, EnumMember = 20, Constant = 21, Struct = 22, TypeParameter = 25 }

// ---------------------------------------------------------------------------
// Server state
// ---------------------------------------------------------------------------

@(private="file")
Document :: struct {
    uri:  string, // exactly as the editor sent it
    path: string,
    key:  string, // lsp_path_key(path)
    text: string,
}

// One check's report. Everything in it lives in `arena`.
@(private="file")
Analysis :: struct {
    arena:  virtual.Arena,
    report: CheckReport,
}

@(private="file")
Server :: struct {
    root:         string, // working directory for `galac check`, the project folder
    exe:          string,
    overlay_path: string,
    docs:         map[string]^Document,       // by uri
    analyses:     map[string]^Analysis,       // by uri of the checked file
    published:    map[string][dynamic]string, // checked uri -> uris it sent errors to
    due:          map[string]time.Tick,       // uri -> when to check it
    shut_down:    bool,
}

// Messages read by the reader thread, waiting for the main thread.
@(private="file")
Inbox :: struct {
    mutex:    sync.Mutex,
    cond:     sync.Cond,
    messages: [dynamic][]byte,
    closed:   bool,
}

lsp_server_main :: proc() {
    s: Server
    exe, err := os.get_executable_path(context.allocator)
    s.exe = exe if err == nil else os.args[0]
    tmp, terr := os.temp_directory(context.allocator)
    if terr != nil do tmp = "."
    s.overlay_path, _ = filepath.join({tmp, fmt.tprintf("gala_lsp_%d.json", os.get_pid())}, context.allocator)
    defer os.remove(s.overlay_path)

    inbox := new(Inbox)
    reader := thread.create_and_start_with_poly_data(inbox, read_messages, context)
    _ = reader

    for {
        message, ok := next_message(inbox, &s)
        if !ok do break
        if message != nil {
            handle_message(&s, message)
            delete(message)
        }
        run_due_checks(&s)
        free_all(context.temp_allocator)
    }
}

// Waits for a message, but no longer than until the next check is due.
// Returns nil (and true) when a check is due first; false when the editor
// closed the connection.
@(private="file")
next_message :: proc(inbox: ^Inbox, s: ^Server) -> ([]byte, bool) {
    sync.mutex_lock(&inbox.mutex)
    defer sync.mutex_unlock(&inbox.mutex)
    for len(inbox.messages) == 0 {
        if inbox.closed do return nil, false
        if len(s.due) == 0 {
            sync.cond_wait(&inbox.cond, &inbox.mutex)
            continue
        }
        soonest := time.Duration(max(i64))
        now := time.tick_now()
        for _, at in s.due do soonest = min(soonest, time.tick_diff(now, at))
        if soonest <= 0 do return nil, true
        sync.cond_wait_with_timeout(&inbox.cond, &inbox.mutex, soonest)
    }
    message := inbox.messages[0]
    ordered_remove(&inbox.messages, 0)
    return message, true
}

// Reader thread: splits stdin into messages.
@(private="file")
read_messages :: proc(inbox: ^Inbox) {
    r: bufio.Reader
    bufio.reader_init(&r, os.to_stream(os.stdin))
    for {
        length := -1
        for {
            line, err := bufio.reader_read_string(&r, '\n', context.temp_allocator)
            if err != nil {
                close_inbox(inbox)
                return
            }
            line = strings.trim_right(line, "\r\n")
            if line == "" {
                if length >= 0 do break
                continue // stray blank line before the headers
            }
            colon := strings.index_byte(line, ':')
            if colon > 0 && strings.equal_fold(strings.trim_space(line[:colon]), "Content-Length") {
                length, _ = strconv.parse_int(strings.trim_space(line[colon + 1:]))
            }
        }
        body := make([]byte, length)
        if _, err := io.read_full(bufio.reader_to_stream(&r), body); err != nil {
            delete(body)
            close_inbox(inbox)
            return
        }
        free_all(context.temp_allocator)

        sync.mutex_lock(&inbox.mutex)
        append(&inbox.messages, body)
        sync.mutex_unlock(&inbox.mutex)
        sync.cond_signal(&inbox.cond)
    }
}

@(private="file")
close_inbox :: proc(inbox: ^Inbox) {
    sync.mutex_lock(&inbox.mutex)
    inbox.closed = true
    sync.mutex_unlock(&inbox.mutex)
    sync.cond_signal(&inbox.cond)
}

// ---------------------------------------------------------------------------
// Sending
// ---------------------------------------------------------------------------

@(private="file")
send :: proc(body: string) {
    header := fmt.tprintf("Content-Length: %d\r\n\r\n", len(body))
    os.write_string(os.stdout, header)
    os.write_string(os.stdout, body)
}

@(private="file")
id_text :: proc(id: json.Value) -> string {
    #partial switch v in id {
    case json.Integer: return fmt.tprintf("%d", v)
    case json.Float:   return fmt.tprintf("%d", i64(v))
    case json.String:
        data, _ := json.marshal(string(v), {}, context.temp_allocator)
        return string(data)
    }
    return "null"
}

@(private="file")
respond_raw :: proc(id: json.Value, result: string) {
    // not fmt: it reads `{` as the start of a placeholder
    send(strings.concatenate({`{"jsonrpc":"2.0","id":`, id_text(id), `,"result":`, result, `}`}, context.temp_allocator))
}

@(private="file")
respond :: proc(id: json.Value, result: $T) {
    data, err := json.marshal(result, {}, context.temp_allocator)
    if err != nil {
        respond_raw(id, "null")
        return
    }
    respond_raw(id, string(data))
}

@(private="file")
respond_error :: proc(id: json.Value, code: int, message: string) {
    msg, _ := json.marshal(message, {}, context.temp_allocator)
    send(strings.concatenate({`{"jsonrpc":"2.0","id":`, id_text(id), `,"error":{"code":`, fmt.tprint(code), `,"message":`, string(msg), `}}`}, context.temp_allocator))
}

@(private="file")
notify :: proc(method: string, params: $T) {
    data, _ := json.marshal(params, {}, context.temp_allocator)
    send(strings.concatenate({`{"jsonrpc":"2.0","method":"`, method, `","params":`, string(data), `}`}, context.temp_allocator))
}

// ---------------------------------------------------------------------------
// Reading JSON values
// ---------------------------------------------------------------------------

@(private="file")
field :: proc(v: json.Value, names: ..string) -> json.Value {
    cur := v
    for name in names {
        obj, ok := cur.(json.Object)
        if !ok do return nil
        cur = obj[name]
    }
    return cur
}

@(private="file")
field_string :: proc(v: json.Value, names: ..string) -> string {
    s, _ := field(v, ..names).(json.String)
    return string(s)
}

@(private="file")
field_int :: proc(v: json.Value, names: ..string) -> int {
    #partial switch n in field(v, ..names) {
    case json.Integer: return int(n)
    case json.Float:   return int(n)
    }
    return 0
}

@(private="file")
field_pos :: proc(params: json.Value) -> LspPos {
    return {field_int(params, "position", "line"), field_int(params, "position", "character")}
}

// ---------------------------------------------------------------------------
// Messages
// ---------------------------------------------------------------------------

@(private="file")
handle_message :: proc(s: ^Server, data: []byte) {
    msg, err := json.parse(data, parse_integers = true, allocator = context.temp_allocator)
    if err != nil do return
    method := field_string(msg, "method")
    id := field(msg, "id")
    params := field(msg, "params")
    is_request := id != nil

    if s.shut_down && method != "exit" {
        if is_request do respond_error(id, -32600, "The server is shutting down.")
        return
    }

    switch method {
    case "initialize":
        initialize(s, params)
        respond_raw(id, `{"capabilities":{` +
            `"positionEncoding":"utf-16",` +
            `"textDocumentSync":{"openClose":true,"change":1,"save":{"includeText":false}},` +
            `"hoverProvider":true,"definitionProvider":true,"referencesProvider":true,` +
            `"documentHighlightProvider":true,"documentSymbolProvider":true,` +
            `"completionProvider":{"triggerCharacters":["."]}},` +
            `"serverInfo":{"name":"galac"}}`)
    case "initialized":
    case "shutdown":
        s.shut_down = true
        respond_raw(id, "null")
    case "exit":
        os.remove(s.overlay_path)
        os.exit(0 if s.shut_down else 1)

    case "textDocument/didOpen":
        uri := field_string(params, "textDocument", "uri")
        set_document(s, uri, field_string(params, "textDocument", "text"))
        s.due[s.docs[uri].uri] = time.tick_now()
    case "textDocument/didChange":
        uri := field_string(params, "textDocument", "uri")
        changes, _ := field(params, "contentChanges").(json.Array)
        if len(changes) > 0 && s.docs[uri] != nil {
            // full text sync was asked for, so the last change is the whole file
            set_document(s, uri, field_string(changes[len(changes) - 1], "text"))
            s.due[s.docs[uri].uri] = time.tick_add(time.tick_now(), CHECK_DELAY)
        }
    case "textDocument/didSave":
        // other open files may import the saved one
        now := time.tick_now()
        for uri in s.docs do s.due[uri] = now
    case "textDocument/didClose":
        close_document(s, field_string(params, "textDocument", "uri"))
        // the others now read that file from disk, which may differ from
        // the editor's unsaved text they were checked against
        now := time.tick_now()
        for uri in s.docs do s.due[uri] = now

    case "textDocument/hover":
        hover(s, id, params)
    case "textDocument/definition":
        definition(s, id, params)
    case "textDocument/references":
        references(s, id, params, highlight = false)
    case "textDocument/documentHighlight":
        references(s, id, params, highlight = true)
    case "textDocument/documentSymbol":
        document_symbols(s, id, params)
    case "textDocument/completion":
        completion(s, id, params)

    case:
        // notifications nobody handles (`$/cancelRequest`, ...) are ignored
        if is_request do respond_error(id, -32601, fmt.tprintf("Unsupported method: %s", method))
    }
}

@(private="file")
initialize :: proc(s: ^Server, params: json.Value) {
    root := ""
    if folders, ok := field(params, "workspaceFolders").(json.Array); ok && len(folders) > 0 {
        root = uri_to_path(field_string(folders[0], "uri"))
    }
    if root == "" {
        if uri := field_string(params, "rootUri"); uri != "" do root = uri_to_path(uri)
    }
    if root == "" do root = strings.clone(field_string(params, "rootPath"))
    if root == "" {
        cwd, _ := os.get_working_directory(context.allocator)
        root = cwd
    }
    s.root = root

    // The editor may run a copy of galac as the server (so the real one can
    // be rebuilt while it runs) and name the real one here; checks then use
    // the newest build without restarting the server.
    if compiler := field_string(params, "initializationOptions", "compilerPath"); compiler != "" {
        path := strings.clone(compiler)
        if !filepath.is_abs(path) {
            joined, _ := filepath.join({s.root, path}, context.allocator)
            path = joined
        }
        s.exe = path
    }
}

@(private="file")
set_document :: proc(s: ^Server, uri, text: string) {
    doc := s.docs[uri]
    if doc == nil {
        doc = new(Document)
        doc.uri = strings.clone(uri)
        doc.path = uri_to_path(uri)
        doc.key = lsp_path_key(doc.path)
        s.docs[doc.uri] = doc
    } else {
        delete(doc.text)
    }
    doc.text = strings.clone(text)
}

@(private="file")
close_document :: proc(s: ^Server, uri: string) {
    doc := s.docs[uri]
    if doc == nil do return
    // its errors go away with it
    publish_all(s, doc.uri, {})
    delete_key(&s.due, doc.uri)
    if a := s.analyses[doc.uri]; a != nil {
        virtual.arena_destroy(&a.arena)
        free(a)
        delete_key(&s.analyses, doc.uri)
    }
    if list, ok := s.published[doc.uri]; ok {
        for u in list do delete(u)
        delete(list)
        delete_key(&s.published, doc.uri)
    }
    delete_key(&s.docs, doc.uri)
    delete(doc.text)
    delete(doc.path)
    delete(doc.key)
    delete(doc.uri)
    free(doc)
}

// ---------------------------------------------------------------------------
// Checking
// ---------------------------------------------------------------------------

@(private="file")
run_due_checks :: proc(s: ^Server) {
    now := time.tick_now()
    ready := make([dynamic]string, context.temp_allocator)
    for uri, at in s.due {
        if time.tick_diff(now, at) <= 0 do append(&ready, uri)
    }
    for uri in ready {
        delete_key(&s.due, uri)
        check_document(s, uri)
    }
}

@(private="file")
check_document :: proc(s: ^Server, uri: string) {
    doc := s.docs[uri]
    if doc == nil do return

    // the text of every open file, saved or not
    Overlay :: struct { files: []struct { path: string `json:"path"`, text: string `json:"text"` } `json:"files"` }
    overlay: Overlay
    overlay.files = make(type_of(overlay.files), len(s.docs), context.temp_allocator)
    i := 0
    for _, d in s.docs {
        overlay.files[i] = {d.path, d.text}
        i += 1
    }
    data, _ := json.marshal(overlay, {}, context.temp_allocator)
    write_err := os.write_entire_file(s.overlay_path, data)

    command := make([dynamic]string, context.temp_allocator)
    append(&command, s.exe, "check", doc.path)
    if write_err == nil do append(&command, fmt.tprintf("-overlay:%s", s.overlay_path))
    _, stdout, stderr, err := os.process_exec({working_dir = s.root, command = command[:]}, context.temp_allocator)

    a := new(Analysis)
    alloc := virtual.arena_allocator(&a.arena)
    out := string(stdout)
    marker := strings.last_index(out, LSP_REPORT_MARKER)
    if err == nil && marker >= 0 && json.unmarshal_string(out[marker + len(LSP_REPORT_MARKER):], &a.report, allocator = alloc) == nil {
        // ok
    } else {
        // galac itself failed (a crash is a compiler bug): say so in the file
        reason := strings.trim_space(string(stderr))
        if err != nil do reason = fmt.tprintf("could not run %s: %v", s.exe, err)
        if reason == "" do reason = "no output"
        if len(reason) > 600 do reason = reason[:600]
        a.report = {entry = strings.clone(doc.path, alloc)}
        diags := make([]CheckDiagnostic, 1, alloc)
        diags[0] = {file = strings.clone(doc.path, alloc), message = fmt.aprintf("galac check failed: %s", reason, allocator = alloc)}
        a.report.diagnostics = diags
    }

    publish_report(s, doc, &a.report)

    // a file that doesn't parse has no names to look up, so keep the last
    // good result for hover and the rest until it parses again
    old := s.analyses[doc.uri]
    if old != nil && !a.report.parsed {
        virtual.arena_destroy(&a.arena)
        free(a)
        return
    }
    if old != nil {
        virtual.arena_destroy(&old.arena)
        free(old)
    }
    s.analyses[doc.uri] = a
}

// The line in `doc` that imports a file named like `path`, so an error with
// no place in this file (in an import, or "Failed to read file") points there.
@(private="file")
import_line :: proc(doc: ^Document, path: string) -> LspRange {
    base := filepath.base(path)
    rest := doc.text
    line := 0
    for text in strings.split_lines_iterator(&rest) {
        t := strings.trim_space(text)
        if (strings.has_prefix(t, "import") || strings.has_prefix(t, "forward")) && base != "" && strings.contains(t, base) {
            return {{line, 0}, {line, utf16_len(text)}}
        }
        line += 1
    }
    return {}
}

@(private="file")
publish_report :: proc(s: ^Server, doc: ^Document, report: ^CheckReport) {
    by_uri := make(map[string][dynamic]Diagnostic, context.temp_allocator)
    by_uri[doc.uri] = make([dynamic]Diagnostic, context.temp_allocator)

    for d in report.diagnostics {
        related := make([dynamic]RelatedInfo, context.temp_allocator)
        for n in d.notes {
            if n.file == "" do continue
            append(&related, RelatedInfo{Location{file_uri(s, n.file), n.range}, n.message})
        }
        diag := Diagnostic{range = d.range, severity = 1, source = "galac", message = d.message, relatedInformation = related[:]}

        if d.file == "" {
            // no location: the best guess is an import line naming the file
            path := d.message[strings.last_index(d.message, " ") + 1:]
            diag.range = import_line(doc, path)
            append(&by_uri[doc.uri], diag)
            continue
        }
        uri := file_uri(s, d.file)
        if uri == doc.uri {
            append(&by_uri[doc.uri], diag)
            continue
        }
        // an error in an imported file: shown in that file, unless it is open
        // (then its own check reports it), and at the import here
        if !is_open(s, d.file) {
            if uri not_in by_uri do by_uri[uri] = make([dynamic]Diagnostic, context.temp_allocator)
            append(&by_uri[uri], diag)
        }
        here := diag
        here.range = import_line(doc, d.file)
        here.message = fmt.tprintf("In imported file %s: %s", relative_to_root(s, d.file), d.message)
        here.relatedInformation = nil
        related_here := make([]RelatedInfo, 1, context.temp_allocator)
        related_here[0] = {Location{uri, d.range}, d.message}
        here.relatedInformation = related_here
        append(&by_uri[doc.uri], here)
    }
    publish_all(s, doc.uri, by_uri)
}

// Sends the errors in `by_uri`, and empty lists for files that had errors
// from this check last time but not now.
@(private="file")
publish_all :: proc(s: ^Server, checked_uri: string, by_uri: map[string][dynamic]Diagnostic) {
    previous := s.published[checked_uri]
    for old in previous {
        if old not_in by_uri do notify("textDocument/publishDiagnostics", PublishDiagnostics{uri = old})
        delete(old)
    }
    delete(previous)

    now := make([dynamic]string)
    for uri, list in by_uri {
        notify("textDocument/publishDiagnostics", PublishDiagnostics{uri = uri, diagnostics = list[:]})
        append(&now, strings.clone(uri))
    }
    if len(by_uri) == 0 {
        delete(now)
        delete_key(&s.published, checked_uri)
        return
    }
    s.published[checked_uri] = now
}

// ---------------------------------------------------------------------------
// Answers
// ---------------------------------------------------------------------------

@(private="file")
contains :: proc(r: LspRange, p: LspPos) -> bool {
    before :: proc(a, b: LspPos) -> bool { return a.line < b.line || (a.line == b.line && a.character <= b.character) }
    return before(r.start, p) && before(p, r.end)
}

@(private="file")
range_size :: proc(r: LspRange) -> int {
    return (r.end.line - r.start.line) * 100_000 + (r.end.character - r.start.character)
}

// The smallest reference around `p` and what it refers to (-1 for none).
@(private="file")
ref_at :: proc(refs: []CheckRef, p: LspPos) -> (range: LspRange, target: int) {
    target = -1
    best := max(int)
    for r in refs {
        if contains(r.range, p) && range_size(r.range) < best {
            best = range_size(r.range)
            range, target = r.range, r.target
        }
    }
    return
}

@(private="file")
code_block :: proc(sb: ^strings.Builder, code: string) {
    fmt.sbprintf(sb, "```gala\n%s\n```", code)
}

@(private="file")
hover :: proc(s: ^Server, id: json.Value, params: json.Value) {
    a := s.analyses[field_string(params, "textDocument", "uri")]
    if a == nil {
        respond_raw(id, "null")
        return
    }
    report := &a.report
    p := field_pos(params)
    sb := strings.builder_make(context.temp_allocator)

    if r, target := ref_at(report.refs, p); target >= 0 {
        d := report.decls[target]
        code_block(&sb, d.detail)
        fmt.sbprintf(&sb, "\n*%s*", d.kind)
        if d.doc != "" do fmt.sbprintf(&sb, "\n\n%s", d.doc)
        respond(id, Hover{MarkupContent{"markdown", strings.to_string(sb)}, r})
        return
    }
    if r, target := ref_at(report.type_refs, p); target >= 0 {
        t := report.types[target]
        code_block(&sb, t.detail)
        if t.kind == "builtin" do strings.write_string(&sb, "\n*builtin type*")
        if t.doc != "" do fmt.sbprintf(&sb, "\n\n%s", t.doc)
        respond(id, Hover{MarkupContent{"markdown", strings.to_string(sb)}, r})
        return
    }
    // otherwise the type of the smallest expression under the cursor
    best := max(int)
    found := -1
    for e, i in report.exprs {
        if contains(e.range, p) && range_size(e.range) < best {
            best = range_size(e.range)
            found = i
        }
    }
    if found >= 0 {
        code_block(&sb, report.exprs[found].type)
        respond(id, Hover{MarkupContent{"markdown", strings.to_string(sb)}, report.exprs[found].range})
        return
    }
    respond_raw(id, "null")
}

@(private="file")
definition :: proc(s: ^Server, id: json.Value, params: json.Value) {
    a := s.analyses[field_string(params, "textDocument", "uri")]
    if a == nil {
        respond_raw(id, "null")
        return
    }
    report := &a.report
    p := field_pos(params)
    if _, target := ref_at(report.refs, p); target >= 0 {
        d := report.decls[target]
        if d.file != "" {
            respond(id, Location{file_uri(s, d.file), d.range})
            return
        }
    }
    if _, target := ref_at(report.type_refs, p); target >= 0 {
        t := report.types[target]
        if t.file != "" {
            respond(id, Location{file_uri(s, t.file), t.range})
            return
        }
    }
    for l in report.links {
        if contains(l.range, p) {
            respond(id, Location{file_uri(s, l.target), {}})
            return
        }
    }
    respond_raw(id, "null")
}

// "find references" and highlighting the other uses of the name under the
// cursor. Only uses in the same file are known (each file is checked as its
// own program).
@(private="file")
references :: proc(s: ^Server, id: json.Value, params: json.Value, highlight: bool) {
    uri := field_string(params, "textDocument", "uri")
    a := s.analyses[uri]
    if a == nil {
        respond_raw(id, "[]")
        return
    }
    report := &a.report
    p := field_pos(params)
    include_declaration := true
    if b, ok := field(params, "context", "includeDeclaration").(json.Boolean); ok do include_declaration = bool(b)

    refs := report.refs
    declared_at: LspRange
    _, target := ref_at(report.refs, p)
    if target >= 0 {
        declared_at = report.decls[target].range
    } else {
        refs = report.type_refs
        _, target = ref_at(report.type_refs, p)
        if target < 0 {
            respond_raw(id, "[]")
            return
        }
        declared_at = report.types[target].range
    }

    locations := make([dynamic]Location, context.temp_allocator)
    highlights := make([dynamic]DocumentHighlight, context.temp_allocator)
    for r in refs {
        if r.target != target do continue
        if !include_declaration && r.range == declared_at do continue
        append(&locations, Location{uri, r.range})
        append(&highlights, DocumentHighlight{r.range, 1})
    }
    if highlight do respond(id, highlights[:])
    else do respond(id, locations[:])
}

@(private="file")
symbol_kind :: proc(kind: string) -> int {
    switch kind {
    case "function": return int(SymbolKind.Function)
    case "struct", "union": return int(SymbolKind.Struct)
    case "enum":     return int(SymbolKind.Enum)
    case "member":   return int(SymbolKind.EnumMember)
    case "field":    return int(SymbolKind.Field)
    case "constant": return int(SymbolKind.Constant)
    case "variable": return int(SymbolKind.Variable)
    }
    return int(SymbolKind.Class)
}

@(private="file")
to_document_symbols :: proc(symbols: []CheckSymbol) -> []DocumentSymbol {
    out := make([]DocumentSymbol, len(symbols), context.temp_allocator)
    for sym, i in symbols {
        out[i] = {sym.name, symbol_kind(sym.kind), sym.range, sym.selection, to_document_symbols(sym.children)}
    }
    return out
}

@(private="file")
document_symbols :: proc(s: ^Server, id: json.Value, params: json.Value) {
    a := s.analyses[field_string(params, "textDocument", "uri")]
    if a == nil {
        respond_raw(id, "[]")
        return
    }
    respond(id, to_document_symbols(a.report.outline))
}

// ---------------------------------------------------------------------------
// Completion
// ---------------------------------------------------------------------------

@(private="file")
decl_completion_kind :: proc(kind: string) -> int {
    switch kind {
    case "function": return int(CompletionKind.Function)
    case "constant": return int(CompletionKind.Constant)
    }
    return int(CompletionKind.Variable)
}

@(private="file")
type_completion_kind :: proc(kind: string) -> int {
    switch kind {
    case "struct", "union": return int(CompletionKind.Struct)
    case "enum":            return int(CompletionKind.Enum)
    }
    return int(CompletionKind.TypeParameter)
}

@(private="file")
member_completion_kind :: proc(kind: string) -> int {
    return int(CompletionKind.EnumMember) if kind == "member" else int(CompletionKind.Field)
}

// The byte offset in `line` of a UTF-16 column.
@(private="file")
byte_offset :: proc(line: string, character: int) -> int {
    units := 0
    for r, i in line {
        if units >= character do return i
        units += 2 if r > 0xFFFF else 1
    }
    return len(line)
}

@(private="file")
utf16_len :: proc(text: string) -> int {
    n := 0
    for r in text do n += 2 if r > 0xFFFF else 1
    return n
}

@(private="file")
line_text :: proc(text: string, line: int) -> string {
    rest := text
    i := 0
    for l in strings.split_lines_iterator(&rest) {
        if i == line do return l
        i += 1
    }
    return ""
}

@(private="file")
is_ident_byte :: proc(c: byte) -> bool {
    return is_alnum(c) || c >= 0x80
}

// A visible declaration called `name`: a local around `p` first, then the
// top-level names, then any local of that name (positions may be out of
// date while typing).
@(private="file")
find_decl :: proc(report: ^CheckReport, name: string, p: LspPos) -> int {
    for d, i in report.decls {
        if d.name == name && d.local && contains(d.container, p) do return i
    }
    for i in report.scope_decls {
        if report.decls[i].name == name do return i
    }
    for d, i in report.decls {
        if d.name == name do return i
    }
    return -1
}

@(private="file")
completion :: proc(s: ^Server, id: json.Value, params: json.Value) {
    uri := field_string(params, "textDocument", "uri")
    doc := s.docs[uri]
    a := s.analyses[uri]
    if doc == nil || a == nil {
        respond_raw(id, "[]")
        return
    }
    report := &a.report
    p := field_pos(params)
    line := line_text(doc.text, p.line)
    end := byte_offset(line, p.character)

    // the word being typed
    start := end
    for start > 0 && is_ident_byte(line[start - 1]) do start -= 1

    items := make([dynamic]CompletionItem, context.temp_allocator)
    seen := make(map[string]bool, context.temp_allocator)
    add :: proc(items: ^[dynamic]CompletionItem, seen: ^map[string]bool, item: CompletionItem) {
        if item.label == "" || seen[item.label] do return
        seen[item.label] = true
        append(items, item)
    }

    if start > 0 && line[start - 1] == '.' {
        // `a.b.` : the names before the dot, read backwards (`p^.x` too)
        chain := make([dynamic]string, context.temp_allocator)
        i := start - 1
        for i > 0 && line[i] == '.' {
            j := i
            if j > 0 && line[j - 1] == '^' do j -= 1
            k := j
            for k > 0 && is_ident_byte(line[k - 1]) do k -= 1
            if k == j do break
            inject_at(&chain, 0, line[k:j])
            i = k - 1
            if i < 0 do break
        }
        if len(chain) > 0 do member_completions(report, chain[:], p, &items, &seen)
        respond(id, items[:])
        return
    }

    for i in report.scope_decls {
        d := report.decls[i]
        add(&items, &seen, {label = d.name, kind = decl_completion_kind(d.kind), detail = d.detail, documentation = d.doc})
    }
    for d in report.decls {
        // locals of the function around the cursor, declared above it
        if !d.local || !contains(d.container, p) do continue
        if d.range.start.line > p.line do continue
        add(&items, &seen, {label = d.name, kind = decl_completion_kind(d.kind), detail = d.detail, documentation = d.doc})
    }
    for st in report.scope_types {
        t := report.types[st.type]
        add(&items, &seen, {label = st.name, kind = type_completion_kind(t.kind), detail = t.detail, documentation = t.doc})
    }
    for k in report.keywords {
        add(&items, &seen, {label = k, kind = int(CompletionKind.Keyword)})
    }
    respond(id, items[:])
}

@(private="file")
member_completions :: proc(report: ^CheckReport, chain: []string, p: LspPos, items: ^[dynamic]CompletionItem, seen: ^map[string]bool) {
    deref :: proc(report: ^CheckReport, t: int) -> int {
        t := t
        for depth := 0; t >= 0 && report.types[t].elem >= 0 && depth < 8; depth += 1 do t = report.types[t].elem
        return t
    }

    t := -1
    if d := find_decl(report, chain[0], p); d >= 0 {
        t = report.decls[d].type
    } else {
        // a type name: `Color.` lists its members
        for st in report.scope_types {
            if st.name == chain[0] { t = st.type; break }
        }
    }
    for name in chain[1:] {
        t = deref(report, t)
        if t < 0 do return
        next := -1
        for m in report.types[t].members {
            if m.name == name { next = m.type; break }
        }
        t = next
    }
    t = deref(report, t)
    if t < 0 do return
    for m in report.types[t].members {
        if seen[m.name] do continue
        seen[m.name] = true
        append(items, CompletionItem{label = m.name, kind = member_completion_kind(m.kind), detail = m.detail})
    }
}

// ---------------------------------------------------------------------------
// Paths and URIs
// ---------------------------------------------------------------------------

// `file:///home/a/x.gala` -> `/home/a/x.gala`; `file:///c%3A/a/x.gala` -> `c:\a\x.gala`
@(private="file")
uri_to_path :: proc(uri: string, allocator := context.allocator) -> string {
    if !strings.has_prefix(uri, "file://") do return strings.clone(uri, allocator)
    rest := uri[len("file://"):]
    sb := strings.builder_make(allocator)
    for i := 0; i < len(rest); i += 1 {
        c := rest[i]
        if c == '%' && i + 2 < len(rest) {
            if v, ok := strconv.parse_int(rest[i + 1:i + 3], 16); ok {
                strings.write_byte(&sb, byte(v))
                i += 2
                continue
            }
        }
        strings.write_byte(&sb, c)
    }
    path := strings.to_string(sb)
    when ODIN_OS == .Windows {
        if len(path) >= 3 && path[0] == '/' && path[2] == ':' do path = path[1:]
        p, _ := strings.replace_all(path, "/", "\\", allocator)
        return p
    } else {
        return path
    }
}

@(private="file")
path_to_uri :: proc(path: string, allocator := context.allocator) -> string {
    p, _ := strings.replace_all(path, "\\", "/", context.temp_allocator)
    sb := strings.builder_make(allocator)
    strings.write_string(&sb, "file://")
    if !strings.has_prefix(p, "/") do strings.write_byte(&sb, '/')
    for i in 0..<len(p) {
        c := p[i]
        switch c {
        case 'a'..='z', 'A'..='Z', '0'..='9', '-', '.', '_', '~', '/', ':':
            strings.write_byte(&sb, c)
        case:
            fmt.sbprintf(&sb, "%%%02X", c)
        }
    }
    return strings.to_string(sb)
}

// The editor's own URI for an open file (editors compare URIs as text), or a
// new one for a file that isn't open.
@(private="file")
file_uri :: proc(s: ^Server, path: string) -> string {
    key := lsp_path_key(path, context.temp_allocator)
    for uri, d in s.docs {
        if d.key == key do return uri
    }
    return path_to_uri(path, context.temp_allocator)
}

@(private="file")
is_open :: proc(s: ^Server, path: string) -> bool {
    key := lsp_path_key(path, context.temp_allocator)
    for _, d in s.docs {
        if d.key == key do return true
    }
    return false
}

@(private="file")
relative_to_root :: proc(s: ^Server, path: string) -> string {
    rel, err := filepath.rel(s.root, path, context.temp_allocator)
    if err != .None do return path
    return rel
}
