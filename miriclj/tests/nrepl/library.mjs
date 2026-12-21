// node miriclj/tests/nrepl/library.mjs [image] [nrepl] [asdf]
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {loadMiricl} from '../../../scripts/miricl-loader.mjs';
import {HostLoopback} from '../../../scripts/host-loopback.mjs';
import {waitFor} from '../../../tests/repl-bridge-fixture.mjs';
import {editorPort} from './application.mjs';
import {connect, readForms} from './wire.mjs';

const [image = 'build/miriclj/miriclj-image.wasm', library = 'miriclj-nrepl.wasm',
  asdf = 'miricl-asdf.wasm'] = process.argv.slice(2);
const payload = await readFile(library);
const fixture = await readFile(new URL('library.lisp', import.meta.url));
const inspector = await readForms('cider-inspect.clj');
const debug = await readForms('cider-debug.clj');
const xref = await readForms('cider-xref.clj');
const snapshotFile = '/external/src/user.clj';
const file = '/miriclj-nrepl.wasm';
const call = '(miriclj/load-library "/miriclj-nrepl.wasm")';
const query = '(nrepl.version/version :version-string)';
const start = '(def running (nrepl.server/start-server :port ' + editorPort + '))';
const stop = '(nrepl.server/stop-server running)';

// Neither a pending input nor a retained session should survive shutdown.
// The old handle remains an ordinary Clojure value after an image restore.
async function exerciseSave(guest, run) {
  const sockets = new HostLoopback(guest, [editorPort]);
  let peer;
  try {
    await assert.rejects(run('(nrepl.server/start-server :port ' + (editorPort + 1) + ')'),
      error => error.diagnostic?.kind === 'io');
    await run('(def ^:dynamic *color* :green)');
    await run('(binding [*color* :blue] ' + start + ')');
    peer = await connect(editorPort);
    const session = (await peer.request({op: 'clone'}))[0]['new-session'];
    const binding = await peer.request({op: 'eval', session, code: '*color* (set! *color* :red)'});
    assert.deepEqual(binding.filter(r => 'value' in r).map(r => r.value), [':blue', ':red']);
    assert.equal(await run('*color*'), ':green');
    assert.equal((await peer.request({op: 'eval', code: '*color*'}))[0].value, ':blue');
    // Leave a live JS graph solely in the session inspector. Stopping the
    // server must release it before the guest image can be saved.
    const page = await peer.request({op: 'eval', session, code: inspector['js-sparse'], inspect: 'true'});
    assert.ok(page.some(r => r.value?.includes('#<hole>')));
    await peer.request({op: 'eval', session, code: inspector['js-clear-history']});
    const push = await peer.request({op: 'cider/inspect-push', session, idx: 0});
    assert.ok(push.some(r => r.value?.includes('JS undefined')));
    const read = peer.send({op: 'eval', session, code: '(def shared-answer 42) (read-line)'});
    await peer.expect(read, reply => reply.status?.includes('need-input'));
    const stopped = (await peer.request({op: 'clone'}))[0]['new-session'];
    const definitions = await peer.request({op: 'eval', session: stopped, code: xref.snapshot, file: snapshotFile});
    assert.ok(definitions.some(r => r.value === "#'user/previous"), JSON.stringify(definitions));
    const channel = peer.send({op: 'cider/init-debugger', session: stopped});
    // Keep an instrumented definition alive across the save. It must not
    // retain the stopped request, the old peer or its debugger channel.
    const definition = await peer.request({op: 'eval', session: stopped, code: debug.instrument});
    assert.ok(definition.some(r => r.value === "#'user/double-charge"));
    peer.send({op: 'eval', session: stopped, code: debug.js});
    await peer.expect(channel, reply => reply.status?.includes('need-debug-input'));
    assert.throws(() => guest.saveImage(), /socket|thread/iu);
    await run(stop);
    await waitFor(() => peer.closed, 'blocked nREPL client shutdown');
    return {image: guest.saveImage(), session};
  } finally {peer?.close(); sockets.close();}
}

async function exerciseRestore(guest, session) {
  const sockets = new HostLoopback(guest, [editorPort]);
  const run = text => guest.evaluateClojure(text);
  let peer;
  try {
    await assert.rejects(connect(editorPort), {code: 'ECONNREFUSED'});
    await run('(def stale running)');
    await run(start);
    await assert.rejects(run('(nrepl.server/stop-server stale)'), error => error.diagnostic?.kind === 'argument');
    peer = await connect(editorPort);
    const missing = await peer.request({op: 'eval', session, code: 'shared-answer'});
    assert.ok(missing.some(reply => reply.status?.includes('unknown-session')));
    const fresh = await peer.request({op: 'eval', code: 'shared-answer'});
    assert.ok(fresh.some(reply => reply.value === '42'));
    const call = await peer.request({op: 'eval', code: debug.plain});
    assert.ok(call.some(reply => reply.value === '43'));
    const methods = await peer.request({op: 'cider/who-implements', ns: 'user', sym: 'answer'});
    const method = methods.at(-1)['who-implements'].impls.find(row => row['dispatch-value'] === ':shared');
    assert.equal(method['file-url'], snapshotFile);
    assert.equal(method.line, 1 + xref.snapshot.split('\n').findIndex(line => line.startsWith('(defmethod answer')));
    // Both native and debug functions retain their references across a
    // save. Re-interning changes the lookup by key, but leaves the debug
    // caller attached to its original Var.
    const callers = async () => {
      const results = await peer.request({op: 'cider/fn-refs', ns: 'user', sym: 'via-key'});
      return results.at(-1)['fn-refs'].map(row => row.name);
    };
    const before = await callers();
    for (const name of ['user/via-key', 'user/previous', 'user/via-var']) assert.ok(before.includes(name));
    await peer.request({op: 'cider/undef', ns: 'user', sym: 'via-key'});
    const changed = await peer.request({op: 'eval', code: xref.restored});
    assert.ok(changed.some(r => r.value === '[42 7]'), JSON.stringify(changed));
    const after = await callers();
    assert.ok(after.includes('user/previous') && !after.includes('user/via-var') && !after.includes('user/via-key'));
    await run(stop);
  } finally {peer?.close(); sockets.close();}
}

for (const order of ['alone', 'before', 'after']) {
  const guest = await loadMiricl(image);
  let saved;
  try {
    const run = text => guest.evaluateClojure(text).then(result => result.value);
    const loadAsdf = async () => {
      guest.mountFile('/asdf.wasm', await readFile(asdf));
      await guest.evaluateAsync('(load "/asdf.wasm")');
    };
    assert.equal(await run("(resolve 'nrepl.version/version)"), 'nil');
    assert.equal(await run("(resolve 'nrepl.server/start-server)"), 'nil');
    for (const [source, kind] of [['(miriclj/load-library)', 'arity'],
      ['(miriclj/load-library "")', 'argument'], ['(miriclj/load-library :no)', 'argument'], [call, 'io']])
      await assert.rejects(run(source), error => error.diagnostic?.kind === kind);
    guest.mountFile(file, payload.subarray(0, 32));
    await assert.rejects(run(call), error => error.diagnostic?.kind === 'io');
    if (order === 'before') await loadAsdf();
    guest.mountFile(file, payload);
    assert.equal(await run(call), 'true');
    assert.equal(await run(query), '"1.8.0"');
    await run('(def first-version nrepl.version/version)');
    guest.mountFile('/library.lisp', fixture);
    await guest.evaluateAsync('(load "/library.lisp")');
    if (order === 'after') await loadAsdf();
    assert.equal(await run(call), 'true');
    assert.equal(await run('(identical? first-version nrepl.version/version)'), 'true');
    await guest.evaluateAsync('(nrepl-library-test::check)');
    if (order === 'alone') {
      await guest.evaluateAsync('(assert (null (find-package :asdf)))');
      saved = await exerciseSave(guest, run);
    }
  } finally {guest.close();}
  if (saved) {
    const restored = await loadMiricl(saved.image);
    try {
      assert.equal((await restored.evaluateClojure(query)).value, '"1.8.0"');
      await exerciseRestore(restored, saved.session);
      await restored.evaluateAsync('(nrepl-library-test::check)');
      restored.mountFile('/bencode.lisp', await readFile(new URL('bencode.lisp', import.meta.url)));
      await restored.evaluateAsync('(load "/bencode.lisp")');
    } finally {restored.close();}
  }
}
console.log('Portable nREPL library loaded alone, with ASDF in both orders, and from a saved application.');
