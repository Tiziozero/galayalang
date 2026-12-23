// OPUS-5.5: new file. Starts the Gala language server (`galac lsp`) for .gala files.
//
// The server is a copy of galac, made at each start, so the real galac can be
// rebuilt while the editor is open (Windows refuses to overwrite a running
// program). The copy is told where the real galac is and runs it for every
// check, so checks always use the newest build. When the real galac changes,
// the server restarts from a fresh copy, so changes to the server itself
// (lsp_server.odin) are picked up too.

const fs = require('fs');
const path = require('path');
const vscode = require('vscode');
const { LanguageClient } = require('vscode-languageclient/node');

let client = null;
let output = null;
let watched = null;
let restartTimer = null;
let starts = 0;

// Copies from earlier starts; one still running can't be removed, which is fine.
function removeOldCopies(storage) {
    for (const name of fs.readdirSync(storage)) {
        if (!name.startsWith('galac-lsp-')) continue;
        try { fs.unlinkSync(path.join(storage, name)); } catch (err) { /* in use */ }
    }
}

function exeName() {
    return process.platform === 'win32' ? 'galac.exe' : 'galac';
}

// The `gala.compilerPath` setting; otherwise galac in the open folder (the
// Gala repository itself); otherwise galac on the PATH.
function findCompiler() {
    const setting = vscode.workspace.getConfiguration('gala').get('compilerPath');
    const folder = vscode.workspace.workspaceFolders && vscode.workspace.workspaceFolders[0];
    if (setting) {
        if (path.isAbsolute(setting) || !folder) return setting;
        return path.join(folder.uri.fsPath, setting);
    }
    if (folder) {
        // ASTRA-6.2 Prefer the current build over any older root binary.
        const built = path.join(folder.uri.fsPath, 'dist', exeName());
        if (fs.existsSync(built)) return built;
        const local = path.join(folder.uri.fsPath, exeName());
        if (fs.existsSync(local)) return local;
    }
    for (const dir of (process.env.PATH || '').split(path.delimiter)) {
        const candidate = path.join(dir, exeName());
        if (dir && fs.existsSync(candidate)) return candidate;
    }
    return null;
}

async function start(context) {
    const compiler = findCompiler();
    if (!compiler || !fs.existsSync(compiler)) {
        vscode.window.showWarningMessage(
            'Gala: galac was not found. Build it in the open folder, put it on your PATH, or set "gala.compilerPath".');
        return;
    }

    const storage = context.globalStorageUri.fsPath;
    fs.mkdirSync(storage, { recursive: true });
    removeOldCopies(storage);
    // a new name each start: the last copy may still be exiting
    starts += 1;
    const copy = path.join(storage, 'galac-lsp-' + process.pid + '-' + starts + (process.platform === 'win32' ? '.exe' : ''));
    try {
        fs.copyFileSync(compiler, copy);
        if (process.platform !== 'win32') fs.chmodSync(copy, 0o755);
    } catch (err) {
        output.appendLine('Could not copy ' + compiler + ': ' + err.message);
        return;
    }

    const serverOptions = { command: copy, args: ['lsp'] };
    const clientOptions = {
        documentSelector: [{ scheme: 'file', language: 'gala' }],
        initializationOptions: { compilerPath: compiler },
        outputChannel: output,
    };
    client = new LanguageClient('gala', 'Gala Language Server', serverOptions, clientOptions);
    await client.start();
    output.appendLine('Started the language server from ' + compiler);
    watch(context, compiler);
}

async function stop() {
    if (!client) return;
    const c = client;
    client = null;
    try { await c.stop(); } catch (err) { /* already stopped */ }
}

async function restart(context) {
    await stop();
    await start(context);
}

// Restart when galac is rebuilt.
function watch(context, compiler) {
    if (watched === compiler) return;
    if (watched) fs.unwatchFile(watched);
    watched = compiler;
    fs.watchFile(compiler, { interval: 1000 }, (now, before) => {
        if (now.mtimeMs === before.mtimeMs || now.size === 0) return;
        // wait for the build to finish writing it
        clearTimeout(restartTimer);
        restartTimer = setTimeout(() => {
            output.appendLine('galac changed, restarting the language server.');
            restart(context);
        }, 1500);
    });
}

function activate(context) {
    output = vscode.window.createOutputChannel('Gala');
    context.subscriptions.push(output);
    context.subscriptions.push(vscode.commands.registerCommand('gala.restartServer', () => restart(context)));
    context.subscriptions.push(vscode.workspace.onDidChangeConfiguration((e) => {
        if (e.affectsConfiguration('gala.compilerPath')) restart(context);
    }));
    return start(context);
}

async function deactivate() {
    if (watched) fs.unwatchFile(watched);
    await stop();
}

module.exports = { activate, deactivate };
