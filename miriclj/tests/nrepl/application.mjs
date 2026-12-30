import assert from 'node:assert/strict';
import {execFile} from 'node:child_process';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {createInterface} from 'node:readline';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {promisify} from 'node:util';
import {HostLoopback} from '../../../scripts/host-loopback.mjs';
import {startHost, testPorts, waitFor} from '../../../tests/repl-bridge-fixture.mjs';
import {connect, readForms} from './wire.mjs';
import {basic, concurrent, language, malformed, options} from './checks.mjs';
import {ciderQueries} from './cider-queries.mjs';
import {ciderXref} from './cider-xref.mjs';
import {ciderInspect} from './cider-inspect.mjs';
import {ciderState} from './cider-state.mjs';
import {ciderStacktrace} from './cider-stacktrace.mjs';
import {ciderTests} from './cider-tests.mjs';
import {ciderDebug} from './cider-debug.mjs';

export const editorPort = 7888 + testPorts.tcp - 4005;
const file = 'miriclj-nrepl.wasm';
const {load, stop} = await readForms('requests.clj');
const start = '(def editor (nrepl.server/start-server :port ' + editorPort + '))';

export async function withEditor(vm, library, check) {
  vm.mountFile('/' + file, await fs.readFile(library));
  const sockets = new HostLoopback(vm, [editorPort]);
  let peer;
  try {
    await vm.evaluateClojure(load);
    const startup = await fs.readFile(new URL('../../nrepl/start.clj', import.meta.url), 'utf8');
    const {namespace} = await vm.evaluateClojure(startup);
    assert.equal(await vm.clojureFunction(namespace + '/start-nrepl!')(editorPort), editorPort);
    peer = await connect(editorPort);
    await check(peer);
    await vm.evaluateClojure(stop);
  } finally {peer?.close(); sockets.close();}
}

export async function editorDirectory(library, site) {
  const directory = await fs.mkdtemp(path.join(os.tmpdir(), 'miriclj-nrepl-'));
  if (site) {
    const {assets} = JSON.parse(await fs.readFile(path.join(site, 'build.json'), 'utf8'));
    for (const name of [...assets, 'build.json', 'miriclj-repl.wasm']) {
      const destination = path.resolve(directory, name);
      assert.ok(destination.startsWith(directory + path.sep));
      await fs.mkdir(path.dirname(destination), {recursive: true});
      await fs.copyFile(path.join(site, name), destination);
    }
  }
  await fs.copyFile(library, path.join(directory, file));
  return directory;
}

export function terminalInput(host) {
  return async (source, prompt = 'user=> ') => {
    const begin = host.output.length;
    host.child.stdin.write(source + '\n');
    await waitFor(() => host.output.length > begin && host.output.endsWith(prompt),
      'terminal command ' + source.slice(0,70), 20000);
    return host.output.slice(begin);
  };
}

async function absent() {
  await assert.rejects(async () => {
    const peer = await connect(editorPort);
    peer.close();
  }, {code: 'ECONNREFUSED'});
}

async function stock() {
  if (!process.env.MIRICLJ_NREPL_CLIENT) return;
  const script = fileURLToPath(new URL('client.clj', import.meta.url));
  const result = await promisify(execFile)(process.env.MIRICLJ_NREPL_CLIENT, [script, String(editorPort)], {timeout: 75000});
  assert.match(result.stdout, /Stock nREPL client verified/u);
  console.log(result.stdout.trim());
}

// Exercise the installed client as shipped, including its initial requests.
// The optional follower is only loaded by the separate reconnect check.
export async function stockCider(reload) {
  const emacs = process.env.MIRICLJ_CIDER_EMACS;
  if (!emacs) return;
  const condition = !reload && (await readForms('cider-debug.clj'))['inline-condition'];
  const script = fileURLToPath(new URL(reload ? 'check-reconnect.el' : 'check-cider.el', import.meta.url));
  const check = promisify(execFile)(emacs, ['-Q', '--batch', '-l', script], {
    env: {...process.env, MIRICLJ_NREPL_PORT: String(editorPort)}, timeout: 100000
  });
  const {child} = check;
  // In batch mode Emacs reads the inline breakpoint condition from stdin.
  if (condition) child.stdin.end(condition + '\n');
  const messages = async () => {
    for await (const line of createInterface({input: child.stderr})) {
      console.log(line);
      // CIDER can demote a connection hook error to a message and still exit successfully.
      assert.doesNotMatch(line, /Error in nREPL response dispatch|Error in one of the .nrepl-response-handler-functions./iu);
      if (reload && line.startsWith('Reload the miriclj page now')) await reload();
    }
  };
  try {await Promise.all([messages(), check]);}
  finally {if (child.exitCode === null) child.kill();}
}

export async function exercise({runtime, host, plain, submit, reload}) {
  const local = terminalInput(host);
  const terminal = plain ? (source, prompt = 'user=> ') => plain.send(source, prompt) : local;
  if (plain) await terminal('(ns user)');
  assert.match(await terminal("(resolve 'nrepl.server/start-server)"), /nil/u);
  await absent();
  assert.match(await terminal(load), /true/u);
  await absent();
  assert.match(await terminal('(def live-count (atom 40))'), /#'user\/live-count/u);
  assert.match(await terminal(start), /#'user\/editor/u);
  assert.match(await terminal('(:port editor)'), new RegExp(String(editorPort),'u'));
  assert.match(await terminal('(nrepl.server/start-server :port ' + editorPort + ')'), /error/i);
  const first = await connect(editorPort);
  const legacy = (await first.request({op: 'clone'}))[0]['new-session'];
  try {
    assert.match(await terminal(load), /true/u);
    const before = host.output;
    const run = code => first.request({op: 'eval', session: legacy, code});
    const result = await run('(ns from.editor) (println "editor-only") (swap! user/live-count + 2)');
    assert.ok(result.some(r => r.value === '42' && r.ns === 'from.editor'), JSON.stringify(result));
    assert.equal(result.map(r => r.out ?? '').join(''), 'editor-only\n');
    assert.doesNotMatch(host.output.slice(before.length), /editor-only/u);
    if (submit) assert.equal(await submit('@live-count'), '42');
    assert.match(await terminal('@live-count'), /42/u);
    if (plain) assert.match(await local('@live-count'), /42/u);
    await terminal("(in-ns 'terminal.external)", 'terminal.external=> ');
    await run("(remove-ns 'terminal.external)");
    assert.match(await terminal("[(ns-name *ns*) ::ready (find-ns 'terminal.external)]"), /\[user :user\/ready nil\]/u);
    await terminal("(in-ns 'terminal.external)", 'terminal.external=> ');
    await run("(remove-ns 'terminal.external) (create-ns 'terminal.external)");
    assert.match(await terminal("[(ns-name *ns*) ::ready (some? (find-ns 'terminal.external))]"),
      /\[user :user\/ready true\]/u);
    await terminal(':terminal-result');
    const waiting = first.send({op:'eval',session:legacy,code:'(read-line)'});
    await first.expect(waiting, r => r.status?.includes('need-input'));
    assert.match(await terminal('[(str (ns-name *ns*)) *1]'), /\["user" :terminal-result\]/u);
    await first.request({op:'stdin',session:legacy,stdin:'editor input\n'});
    assert.ok((await first.complete(waiting)).some(r => r.value === '"editor input"'));
    await basic(editorPort);
    await language(editorPort);
    await options(editorPort);
    await concurrent(editorPort);
    await malformed(editorPort);
    await ciderQueries(editorPort);
    await ciderXref(editorPort);
    await ciderInspect(editorPort);
    await ciderState(editorPort);
    await ciderStacktrace(editorPort);
    await ciderTests(editorPort);
    await ciderDebug(editorPort);
    await stock();
    await stockCider();
    await terminal(stop);
    await waitFor(() => first.closed, 'nREPL listener shutdown');
    await absent();
    assert.match(await terminal(start), /#'user\/editor/u);
  } finally {first.close();}

  const fresh = await connect(editorPort);
  try {
    const previous = await fresh.request({op:'eval',session:legacy,code:'42'});
    assert.ok(previous.some(r => r.status?.includes('unknown-session')));
    assert.ok((await fresh.request({op:'eval',code:'@user/live-count'})).some(r => r.value === '42'));
    if (reload) {
      const old = (await fresh.request({op:'clone'}))[0]['new-session'];
      const read = fresh.send({op:'eval',session:old,code:'(read-line)'});
      await fresh.expect(read,r => r.status?.includes('need-input'));
      const partial = '(def dirty';
      assert.match(await plain.send(partial, '... '), /\.\.\. /u);
      await reload();
      await waitFor(() => fresh.closed, 'retire stale nREPL connection');
      await absent();
      assert.match(await terminal("(resolve 'user/live-count)"), /nil/u);
      assert.match(await terminal(load), /true/u);
      assert.match(await terminal(start), /#'user\/editor/u);
      const next = await connect(editorPort);
      try {
        assert.ok((await next.request({op:'eval',session:old,code:'42'})).some(r => r.status?.includes('unknown-session')));
        assert.ok((await next.request({op:'eval',code:'(+ 39 3)'})).some(r => r.value === '42'));
      } finally {next.close();}
      await stockCider(async () => {
        await reload();
        assert.match(await terminal(load), /true/u);
        assert.match(await terminal(start), /#'user\/editor/u);
      });
    }
    await terminal(stop);
    await absent();
  } finally {fresh.close();}
  console.log(runtime + ' passed nREPL bencode, live application, sessions, input, interrupt, lookup, CIDER and reconnect.');
}

if (process.argv[1] && import.meta.url === pathToFileURL(path.resolve(process.argv[1])).href) {
  const [binary = 'build/miriclj/miriclj-repl.wasm', library = file] = process.argv.slice(2);
  const directory = await editorDirectory(library);
  let host;
  try {
    host = await startHost('node', binary, 'local', directory, {editor:[editorPort]});
    await waitFor(() => host.output.endsWith('user=> '), 'the initial miriclj prompt', 20000);
    await exercise({runtime:'Node terminal',host});
  } catch (error) {
    if (host) console.error(host.output.slice(-1500), host.diagnostics.slice(-1500));
    throw error;
  } finally {
    await host?.close();
    await fs.rm(directory, {recursive:true,force:true});
  }
}
