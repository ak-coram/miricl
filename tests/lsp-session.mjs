import assert from 'node:assert/strict';

// Each edit addresses the original text. Applying from the end also lets
// us check for overlaps independently of the order the server chooses.
export function applyIndentation(text, edits) {
  const lines = text.split('\n');
  let next;
  for (const {range: {start, end}, newText} of (edits ?? []).toSorted((a, b) =>
    b.range.start.line - a.range.start.line || b.range.start.character - a.range.start.character)) {
    const line = lines[start.line];
    assert.equal(start.line, end.line);
    assert(start.character >= 0 && start.character <= end.character);
    assert(end.character <= /^[ \t]*/u.exec(line)[0].length, line);
    if (next?.line === start.line) assert(end.character <= next.character, line);
    assert.match(newText, /^ *$/u);
    lines[start.line] = line.slice(0, start.character) + newText + line.slice(end.character);
    next = start;
  }
  return lines.join('\n');
}

// Exercise the same JSON transport used by the offline worksheet.
export async function withSession(loadMiricl, image, library, connect, encoding, push, run, options = {}) {
  let handle, deliver, project, id = 0;
  const replies = [], errors = [];
  const worksheet = {
    listen(fn) {handle = fn;},
    send(text) {
      const msg = JSON.parse(text);
      if (deliver) deliver(msg);
      else replies.push(msg);
    },
  };
  const other = {get trigger() {errors.push('Completion read the trigger getter');}};
  const imports = options.project ? {miriclLsp: {project: () => project}} : undefined;
  const vm = await loadMiricl(image, {modules: {worksheet, 'other-api': other}, imports,
    onThreadError: e => errors.push(e.message)});
  try {
    project = await options.project?.(vm);
    vm.mountFile('/worksheet-lsp.wasm', library);
    await vm.evaluateAsync(connect, {source: '/connect.lisp', eof: true});
    function send(method, params, id) {handle(JSON.stringify({jsonrpc: '2.0', method, params, id}));}
    async function receive() {
      if (replies.length) return replies.shift();
      return new Promise((resolve, reject) => {
        const timer = setTimeout(() => reject(Error('LSP timeout ' + JSON.stringify(errors))), 30000);
        deliver = msg => {deliver = null; clearTimeout(timer); resolve(msg);};
      });
    }
    async function request(method, params) {
      send(method, params, ++id);
      const msg = await receive();
      if (msg.id !== id || msg.error) throw Error(method + ' ' + JSON.stringify(msg));
      return msg.result;
    }
    const textDocument = push ? {publishDiagnostics: {versionSupport: true}} : {
      diagnostic: {}, formatting: {}, rangeFormatting: {rangesSupport: true}, onTypeFormatting: {},
    };
    const {capabilities} = await request('initialize',
      {...options.initialize, capabilities: {general: {positionEncodings: [encoding]}, textDocument,
        ...options.capabilities}});
    send('initialized', {});
    await run({vm, project, capabilities, send, request, receive,
      open(uri, text, version = 1) {
        const languageId = uri.endsWith('.el') ? 'elisp' : 'common-lisp';
        send('textDocument/didOpen', {textDocument: {uri, version, text, languageId}});
      },
      change(uri, text, version, range) {
        send('textDocument/didChange', {textDocument: {uri, version}, contentChanges: [{text, range}]});
      },
      close(uri) {send('textDocument/didClose', {textDocument: {uri}});},
      async pull(uri) {return (await request('textDocument/diagnostic', {textDocument: {uri}})).items;},
    });
    await request('shutdown', {});
    send('exit', {});
    if (errors.length) throw Error(JSON.stringify(errors));
  } finally {vm.close();}
}

// Replay a prepared project through the Node provider and the worksheet's
// in-memory mounts. The browser test needs no dev server or network access.
export async function withProjectFiles(image, library, extensions, files, run) {
  const fs = await import('node:fs/promises');
  const path = await import('node:path');
  const {pathToFileURL} = await import('node:url');
  const {loadMiricl} = await import('../scripts/miricl-loader.mjs');
  const {nodeProject} = await import('../scripts/lsp-project.mjs');
  const {browserProject} = await import('../repl/project.mjs');
  const args = [loadMiricl, await fs.readFile(image), await fs.readFile(library),
    await fs.readFile('repl/connect.lisp', 'utf8')];
  const directory = await fs.mkdtemp('build/lsp-project-');
  try {
    const write = async (file, text) => {
      const target = path.join(directory, file);
      await fs.mkdir(path.dirname(target), {recursive: true});
      await fs.writeFile(target, text);
    };
    for (const [file, text] of Object.entries(files)) await write(file, text);
    const url = file => pathToFileURL(path.resolve(directory, file)).href;
    await withSession(...args, 'utf-8', false,
      client => run(client, url, write, text => new TextEncoder().encode(text).length),
      {project: () => nodeProject(directory, extensions)});
  } finally { await fs.rm(directory, {force: true, recursive: true}); }

  const prefix = 'file:///project/';
  const url = file => prefix + file.split('/').map(encodeURIComponent).join('/');
  const mount = (vm, file, text) => vm.mountFile('/' + file, new TextEncoder().encode(text));
  await withSession(...args, 'utf-32', false,
    client => run(client, url, (file, text) => mount(client.vm, file, text), text => [...text].length,
      uri => client.project.read(uri)),
    {project(vm) {
      for (const [file, text] of Object.entries(files)) mount(vm, file, text);
      return browserProject(vm, prefix, extensions, Object.keys(files));
    }});
}
