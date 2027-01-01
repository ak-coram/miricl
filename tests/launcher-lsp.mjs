// Exercise the packaged server over both Content-Length transports. Use
// native paths in the disposable launcher project, including drive letters.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import fs from 'node:fs/promises';
import net from 'node:net';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {testPorts, waitFor} from './repl-bridge-fixture.mjs';

function client(input, output) {
  let pending = Buffer.alloc(0), serial = 0, failure;
  output.on('data', chunk => {pending = Buffer.concat([pending, chunk]);});
  output.on('error', error => {failure = error;});
  function send(method, params, id) {
    const body = JSON.stringify({jsonrpc: '2.0', method, params, id});
    input.write('Content-Length: ' + Buffer.byteLength(body) + '\r\n\r\n' + body);
  }
  async function request(method, params) {
    send(method, params, ++serial);
    let response;
    await waitFor(() => {
      if (failure) throw failure;
      const end = pending.indexOf('\r\n\r\n');
      if (end >= 0) {
        const header = pending.toString('latin1', 0, end);
        const length = /^Content-Length: *(\d+)$/imu.exec(header);
        assert.ok(length, header);
        const next = end + 4 + Number(length[1]);
        if (pending.length >= next) {
          response = JSON.parse(pending.toString('utf8', end + 4, next));
          pending = pending.subarray(next);
          return true;
        }
      }
      assert(!output.destroyed, method + ' stream closed before reply');
    }, method, 30000);
    assert.equal(response.id, serial, JSON.stringify(response));
    assert.equal(response.error, undefined, method + ' ' + JSON.stringify(response));
    return response.result;
  }
  return {send, request};
}

export {client as launcherLspClient};

function site(uri, text) {
  const rows = text.split(/\r?\n/u);
  const line = rows.findLastIndex(row => row.includes('transform'));
  const character = rows[line].indexOf('transform');
  return {uri, range: {start: {line, character}, end: {line, character: character + 'transform'.length}}};
}

async function checkCiderFiles(port, root, source, caller, {send, open, uri, definition, errors}) {
  const {connect} = await import('../miriclj/tests/nrepl/wire.mjs');
  // The namespace deliberately differs from the path. Only an explicit
  // load-file can supply this Var, even with the project file present.
  const ns = 'cider.outside', relative = 'alien/live.clj';
  const external = path.resolve(root, '..', relative), project = path.resolve(root, relative);
  const live = source.replace('lint.provider', ns);
  const other = live.replace('[value] value', '[] 0');
  await fs.mkdir(path.dirname(project));
  await fs.writeFile(project, other);
  await fs.mkdir(path.dirname(external));
  await fs.writeFile(external, live);
  const peer = await connect(port);
  try {
    const session = (await peer.request({op: 'clone'}))[0]['new-session'];
    assert.ok(session);
    async function load(file, name) {
      const replies = await peer.request({session, op: 'load-file', file, 'file-path': name, 'file-name': 'live.clj'});
      assert.ok(!replies.some(r => r.status?.includes('eval-error')), JSON.stringify(replies));
      const info = (await peer.request({session, op: 'cider/info', ns, sym: 'transform'})).at(-1);
      assert.equal(info.file, name, JSON.stringify(info));
    }
    send('textDocument/didChange', {textDocument: {uri, version: 2},
      contentChanges: [{text: caller.replace('lint.provider', ns)}]});
    assert.ok(!await errors());
    // Both names come from the client. The absolute POSIX spelling
    // happens to name a different file under the guest mount.
    for (const [file, target] of [[external, pathToFileURL(external).href],
      ['/alien/live.clj', 'file:///alien/live.clj']]) {
      await load(live, file);
      assert.ok(await errors(), 'The live function needs one argument: ' + file);
      open(target, live);
      assert.deepEqual(await definition(), [site(target, live)]);
      send('textDocument/didChange', {textDocument: {uri: target, version: 2}, contentChanges: [{text: other}]});
      assert.ok(!await errors(), 'The open buffer supplies the edited signature.');
      send('textDocument/didClose', {textDocument: {uri: target}});
      assert.ok(!(await definition())?.length, 'A closed external source must not jump to ' + project);
      assert.ok(await errors(), 'Closing the buffer restores the live signature: ' + file);
    }
    for (const name of [relative, project]) {
      await load(other, name);
      assert.deepEqual(await definition(), [site(pathToFileURL(project).href, other)]);
      assert.ok(!await errors());
    }
  } finally {
    peer.close();
    await fs.unlink(external);
    await fs.rmdir(path.dirname(external));
  }
}

export async function testLauncherLsp(launch, root, suffix) {
  const clj = suffix === '.clj', languageId = clj ? 'clojure' : 'common-lisp';
  const file = name => path.join(root, name);
  const uri = name => pathToFileURL(file(name)).href;
  const provider = clj ? 'lint/provider.clj' : 'provider.lisp', caller = 'sub/caller' + suffix;
  const defaultProvider = '../lint/provider.cljc';
  if (clj) {
    await fs.mkdir(path.dirname(file(provider)));
    await fs.rename(file('provider' + suffix), file(provider));
    // The launcher starts one level above the --directory fixture. Give
    // each directory its own required namespace with a distinct URI.
    await fs.mkdir(path.dirname(file(defaultProvider)));
    await fs.copyFile(file(provider), file(defaultProvider));
  }
  const source = await fs.readFile(file(provider), 'utf8');
  const text = await fs.readFile(file(caller), 'utf8');
  // For Clojure the open caller is outside --directory. The unopened
  // sub/caller.clj on disk must not contribute another reference.
  const call = site(uri(clj ? '../outside #1 %λ.clj' : caller), text);
  const at = {textDocument: {uri: call.uri}, position: call.range.start};
  async function check({request, send}, target, initialize = {}, {loaded = false, nrepl} = {}) {
    const declaration = site(uri(target), source);
    const {capabilities} = await request('initialize', {...initialize, processId: null, capabilities: {
      textDocument: {diagnostic: {}},
    }});
    assert.equal(capabilities.workspace?.workspaceFolders, undefined);
    send('initialized', {});
    function open(uri, text) {
      send('textDocument/didOpen', {textDocument: {uri, languageId, text, version: 1}});
    }
    open(call.uri, text);
    const definition = () => request('textDocument/definition', at);
    const errors = async () => (await request('textDocument/diagnostic', {textDocument: at.textDocument}))
      .items.some(issue => issue.code === 'invalid-arity');
    const byUri = (a, b) => a.uri.localeCompare(b.uri);
    const references = async includeDeclaration => (await request('textDocument/references', {
      ...at, context: {includeDeclaration},
    })).sort(byUri);
    const symbols = () => request('workspace/symbol', {query: 'transform'});
    if (!clj) {
      // Stdio starts with no project declarations. TCP shares a live image
      // in which we evaluated the provider before opening the connection.
      assert.deepEqual(await symbols(), []);
      if (loaded) assert.deepEqual(await definition(), [declaration]);
      else assert.ok(!(await definition())?.length);
      assert.equal(await errors(), loaded);
      open(declaration.uri, source);
    }
    assert.deepEqual(await definition(), [declaration]);
    assert.ok((await request('textDocument/hover', at))?.contents?.value.includes('value'));
    assert.ok(await errors(), 'The saved provider diagnoses the bad call.');
    assert.deepEqual(await references(false), [call]);
    assert.deepEqual(await references(true), [call, declaration].sort(byUri));
    assert.deepEqual((await symbols()).map(item => item.location), [declaration]);
    if (clj) open(declaration.uri, '');
    else send('textDocument/didChange', {textDocument: {uri: declaration.uri, version: 2},
      contentChanges: [{text: ''}]});
    assert.ok(!(await definition())?.length);
    assert.equal(await request('textDocument/hover', at), null);
    assert.ok(!await errors(), 'A deletion in the open buffer hides the saved provider.');
    send('textDocument/didClose', {textDocument: {uri: declaration.uri}});
    if (clj || loaded) assert.deepEqual(await definition(), [declaration]);
    else assert.ok(!(await definition())?.length);
    assert.equal(await errors(), clj || loaded);
    if (nrepl) await checkCiderFiles(nrepl, root, source, text, {send, open, uri: call.uri, definition, errors});
    await request('shutdown', {});
    send('exit', {});
  }
  const other = uri('..');
  const stdio = (target, initialize) => (input, _ready, output) => check(client(input, output), target, initialize);
  await launch(['--lsp'], stdio(clj ? defaultProvider : provider));
  if (clj) await launch(['--directory', root, '--lsp', '--stdio'], stdio(provider, {rootUri: other}));
  const port = testPorts.tcp + 7;
  const flags = ['--lsp-port', String(port), '--directory', root];
  if (clj) flags.push('--nrepl');
  await launch(flags, async (input, ready) => {
    // The guest filename and the client's native file URI differ here.
    // Hiding the saved source must also suppress stale live signatures.
    if (!clj) input.write('(progn (load "' + provider + '") :project-ready)\n');
    await ready(clj ? '' : ':PROJECT-READY', /lsp listening on 127\.0\.0\.1:/u);
    const listening = /nrepl listening on 127\.0\.0\.1:(\d+)\s/u;
    const nrepl = clj && Number(listening.exec(await ready('', listening))[1]);
    if (clj) assert.ok(nrepl > 0);
    const socket = net.connect(port, '127.0.0.1');
    try {
      await once(socket, 'connect');
      await check(client(socket, socket), provider,
        clj ? {workspaceFolders: [{name: 'other', uri: other}]} : {}, {loaded: !clj, nrepl});
      await once(socket, 'end', {signal: AbortSignal.timeout(10000)});
    } finally {socket.destroy();}
    input.write(clj ? '(miriclj/quit)\n' : '(miricl:quit)\n');
  });
  if (clj) {
    await fs.unlink(file(defaultProvider));
    await fs.rmdir(path.dirname(file(defaultProvider)));
  }
}
