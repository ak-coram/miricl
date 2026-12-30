// The launcher is a pull-diagnostics client. All parsing, name resolution
// and lint rules belong to the editor library embedded in this launcher.
import {once} from 'node:events';
import fs from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {diagnosticUI} from '../repl/repl-diagnostics.mjs';
import {loadMiricl} from './miricl-loader.mjs';

const skip = new Set(['.git', '.hg', '.svn', '.bzr', '_darcs', '.git-cache', 'node_modules']);
const escape = diagnosticUI.escape;
const MiB = 1024 * 1024;
const levels = [null, 'error', 'warning', 'info', 'hint'];

// Submodules and worktrees use a .git file, independent checkouts a
// directory. Check before listing the nested project. An explicit path
// makes that project a scan root too.
async function nestedProject(directory) {
  try {
    const marker = await fs.lstat(path.join(directory, '.git'));
    return marker.isFile() || marker.isDirectory();
  } catch (error) {
    if (error.code !== 'ENOENT') throw error;
    return false;
  }
}

async function sourceFiles(paths, extensions) {
  const files = new Map(), visited = new Set();
  async function visit(file, entry) {
    const stat = entry ?? await fs.lstat(file);
    if (stat.isSymbolicLink()) return;
    const absolute = path.resolve(file);
    if (stat.isDirectory()) {
      if (visited.has(absolute) || (entry && await nestedProject(file))) return;
      visited.add(absolute);
      for (const child of await fs.readdir(file, {withFileTypes: true})) {
        if (!skip.has(child.name)) await visit(path.join(file, child.name), child);
      }
    } else if (stat.isFile()) {
      // An explicitly named file can be a script with no extension.
      if ((!entry || extensions.includes(path.extname(file).toLowerCase())) && !files.has(absolute))
        files.set(absolute, file);
    } else if (!entry) throw Error(`${escape(file)}: expected a regular file or directory.`);
  }
  for (const root of paths) await visit(path.normalize(root));
  return [...files.values()].sort().map(file => ({file, uri: pathToFileURL(file).href}));
}

async function readSource(file) {
  const bytes = await fs.readFile(file);
  try { return new TextDecoder('utf-8', {fatal: true}).decode(bytes); }
  catch { throw Error(`${escape(file)}: expected UTF-8 source.`); }
}

function client() {
  // One outstanding request. The in-process callback sends JSON strings
  // synchronously and the guest dispatcher replies on its green thread.
  let dispatch, pending, failure, id = 0;
  function fail(error) {
    failure = error;
    pending?.reject(error);
  }
  function receive(text) {
    const response = JSON.parse(text);
    if (!pending || response.id !== id) fail(Error('Unexpected LSP response.'));
    else if (response.error) fail(Error(response.error.message));
    else pending.resolve(response.result);
  }
  function send(text) {
    if (failure) throw failure;
    dispatch(text);
  }
  async function request(method, params) {
    pending = Promise.withResolvers();
    try {
      send(JSON.stringify({jsonrpc: '2.0', id: ++id, method, params}));
      return await pending.promise;
    } finally { pending = undefined; }
  }
  return {send, request, onThreadError: fail,
    imports: {miriclLint: {listen(handler) {dispatch = handler;}, sender: () => receive}}};
}

function byPosition(a, b) {
  return a.range.start.line - b.range.start.line || a.range.start.character - b.range.start.character
    || a.severity - b.severity;
}

async function analyze(vm, {request, send}, entry, languageId, files, counts) {
  await vm.evaluateAsync(entry, {eof: true});
  const {capabilities} = await request('initialize', {capabilities: {
    general: {positionEncodings: ['utf-32']}, textDocument: {diagnostic: {}},
  }});
  if (!capabilities.diagnosticProvider || capabilities.positionEncoding !== 'utf-32')
    throw Error('The embedded LSP must support pull diagnostics and UTF-32 positions.');
  send(JSON.stringify({jsonrpc: '2.0', method: 'initialized', params: {}}));

  // Give the dispatcher a chance to drain queued source text while
  // retaining one index across the whole project.
  let queued = 0, bytes = 0;
  for (const {file, uri} of files) {
    const text = await readSource(file);
    const open = JSON.stringify({jsonrpc: '2.0', method: 'textDocument/didOpen',
      params: {textDocument: {uri, languageId, version: 1, text}}});
    const size = Buffer.byteLength(open);
    send(open);
    bytes += size;
    if (++queued >= 96 || bytes >= 7 * MiB) {
      await request('textDocument/documentSymbol', {textDocument: {uri}});
      queued = bytes = 0;
    }
  }
  for (const {file, uri} of files) {
    const {items} = await request('textDocument/diagnostic', {textDocument: {uri}});
    let output = '';
    for (const {range: {start}, severity, message, code} of items.sort(byPosition)) {
      if (severity === 1) counts.errors++;
      if (severity === 2) counts.warnings++;
      const suffix = code == null ? '' : ` [${escape(code)}]`;
      output += `${escape(file)}:${start.line + 1}:${start.character + 1}: ${levels[severity]}: ${escape(message)}${suffix}\n`;
    }
    if (output && !process.stdout.write(output)) await once(process.stdout, 'drain');
  }
  await request('shutdown', {});
  send(JSON.stringify({jsonrpc: '2.0', method: 'exit', params: {}}));
}

export async function lintPaths(asset, loadEditor, paths) {
  const start = performance.now(), counts = {errors: 0, warnings: 0};
  const {languageId, extensions} = JSON.parse(asset('lint'));
  const names = await sourceFiles(paths, extensions);
  if (names.length) {
    const connection = client();
    const vm = await loadMiricl(asset('image'), {
      imports: connection.imports, onThreadError: connection.onThreadError,
      onOutput: text => process.stderr.write(text),
    });
    try {
      await loadEditor(vm, 'lsp');
      const entry = asset('lintClient').toString();
      await analyze(vm, connection, entry, languageId, names, counts);
    } finally { vm.close(); }
  }
  console.log(`linting took ${Math.round(performance.now() - start)}ms, errors: ${counts.errors}, warnings: ${counts.warnings}`);
  return counts.errors ? 3 : counts.warnings ? 2 : 0;
}
