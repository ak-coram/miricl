// Exercise the real launcher without requiring a physical display or clients.
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {mkdtemp, readFile, rm} from 'node:fs/promises';
import net from 'node:net';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {connectEditor} from '../../tests/editor-wire.mjs';
import {connect as connectNrepl} from '../../miriclj/tests/nrepl/wire.mjs';
import {launcherLspClient} from '../../tests/launcher-lsp.mjs';
import {launcherTimeouts} from '../../tests/launcher-fixture.mjs';
import {testPorts, waitFor} from '../../tests/repl-bridge-fixture.mjs';

const launcher = path.resolve(process.argv[2] ?? 'build/mirimacs', 'node.mjs');
const cwd = await mkdtemp(path.join(tmpdir(), 'mirimacs-services-'));
const [define, call, source] = (await readFile(new URL('servers.lisp', import.meta.url), 'utf8'))
  .trimEnd().split(/\r?\n/u);

async function lsp(input, output, live) {
  const {request, send} = launcherLspClient(input, output);
  const {capabilities} = await request('initialize',
    {processId: process.pid, capabilities: {textDocument: {diagnostic: {}}}});
  assert.ok(capabilities.hoverProvider);
  send('initialized', {});
  const uri = pathToFileURL(path.join(cwd, 'probe.lisp')).href;
  send('textDocument/didOpen', {textDocument: {uri, languageId: 'common-lisp', version: 1, text: source}});
  const hover = await request('textDocument/hover', {textDocument: {uri}, position: {line: 0, character: 4}});
  if (live) assert.match(hover?.contents.value, /A live probe/u);
  else assert.equal(hover, null);
  await request('shutdown', {});
  send('exit', {});
}

async function run(flags, check) {
  const child = spawn(process.execPath, [launcher, ...flags], {cwd, timeout: launcherTimeouts.exit,
    env: {...process.env, HOME: cwd, USERPROFILE: cwd, DISPLAY: 'test', XDG_CACHE_HOME: cwd}});
  const exited = once(child, 'close');
  let diagnostics = '';
  child.stderr.on('data', chunk => {diagnostics += chunk;});
  try {
    await check(child, () => diagnostics);
    child.stdin.end();
    assert.deepEqual(await exited, [0, null], diagnostics);
  } catch (error) {
    child.kill();
    await exited;
    error.message += '\n' + diagnostics;
    throw error;
  }
}

async function listeners(flags, check) {
  await run(['-nw', '--batch', ...flags,
    '--load', fileURLToPath(new URL('servers.el', import.meta.url))], async (child, log) => {
    let output = '';
    child.stdout.on('data', chunk => {output += chunk;});
    await waitFor(() => {
      assert.equal(child.exitCode, null, output + log());
      return output.includes('servers ready> ');
    }, 'mirimacs listeners', launcherTimeouts.ready);
    const ports = new Map(Array.from(log().matchAll(/(swank|slynk|lsp|nrepl) listening on 127\.0\.0\.1:(\d+)/gu),
      ([, name, number]) => [name, Number(number)]));
    assert.equal(new Set(ports.values()).size, ports.size);
    await check(ports);
    child.stdin.write('done\n');
  });
}

async function nrepl(port) {
  assert.ok(port > 0);
  const peer = await connectNrepl(port);
  try {
    const [{'new-session': session}] = await peer.request({op: 'clone'});
    assert.ok(session);
    const code = await readFile(new URL('servers.clj', import.meta.url), 'utf8');
    const messages = await peer.request({op: 'eval', session, code});
    assert.ok(messages.some(message => message.value === '42'), JSON.stringify(messages));
    await peer.request({op: 'close', session});
  } finally {peer.close();}
}

try {
  await run(['--lsp', '--stdio', '--clientProcessId=' + process.pid],
    child => lsp(child.stdin, child.stdout, false));
  const port = testPorts.tcp + 12;
  await listeners(['--swank', '--slynk', '--nrepl', '--lsp-port=' + port], async ports => {
    assert.equal(ports.get('lsp'), port);
    await nrepl(ports.get('nrepl'));
    for (const [service, message, reply] of [['swank', define, /mirimacs-server-probe/iu],
      ['slynk', call, /"42/u]]) {
      const peer = await connectEditor(ports.get(service));
      try {
        peer.send(message);
        assert.match(await peer.read(/^\(:return \(:ok /u), reply);
      } finally {peer.socket.destroy();}
    }
    const socket = net.connect(port, '127.0.0.1');
    try {
      await once(socket, 'connect');
      await lsp(socket, socket, true);
      await once(socket, 'end', {signal: AbortSignal.timeout(10000)});
    } finally {socket.destroy();}
  });
  await listeners(['--nrepl-port', String(port + 1)], async ports => {
    assert.deepEqual([...ports], [['nrepl', port + 1]]);
    await nrepl(port + 1);
  });
  console.log('mirimacs Common Lisp stdio, Swank, Slynk, live LSP and Clojure nREPL passed.');
} finally {
  await rm(cwd, {force: true, recursive: true});
}
