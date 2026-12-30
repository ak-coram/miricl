import assert from 'node:assert/strict';
import {once} from 'node:events';
import {setTimeout as delay} from 'node:timers/promises';
import {readForms, connect, encode} from './wire.mjs';

const code = await readForms('requests.clj');
const status = (replies, label) => replies.some(r => r.status?.includes(label));
const values = replies => replies.filter(r => 'value' in r).map(r => r.value);
const text = (replies, stream) => replies.map(r => r[stream] ?? '').join('');
const assertStatus = (replies, ...expected) => {
  for (const label of expected) assert.ok(status(replies, label), label + ' missing from ' + JSON.stringify(replies));
};
const assertValues = (replies, ...expected) => assert.deepEqual(values(replies), expected, JSON.stringify(replies));
const one = replies => {
  assert.equal(replies.length, 1, JSON.stringify(replies));
  return replies[0];
};
const clone = async (peer, session) => {
  const reply = one(await peer.request(session ? {op: 'clone', session} : {op: 'clone'}));
  const id = reply['new-session'];
  assert.equal(typeof id, 'string', JSON.stringify(reply));
  return id;
};

export async function basic(port) {
  const peer = await connect(port);
  try {
    // Captured from nrepl.transport, sent in individual octets. Follow it
    // with two complete requests in the same write.
    const request = Buffer.from('d2:id5:hello2:op8:describee');
    assert.deepEqual(encode({id: 'hello', op: 'describe'}), request);
    for (const byte of request) {
      peer.socket.write(Buffer.of(byte));
      await delay(1);
    }
    const desc = one(await peer.complete('hello'));
    assert.equal(peer.messages[0], desc, 'An unsolicited greeting arrived.');
    assert.equal(desc.versions.nrepl['version-string'], '1.8.0');
    assert.ok(!desc.versions.java);
    assert.ok(desc.middleware?.length);
    assert.equal(desc.aux['current-ns'], 'user');
    for (const op of ['eval', 'load-file', 'describe', 'clone', 'ls-sessions', 'close', 'stdin',
      'interrupt', 'lookup', 'completions']) assert.ok(op in desc.ops, op);
    peer.socket.write(Buffer.from('d2:id1:a2:op5:cloneed2:id1:b2:op5:clonee'));
    const a = one(await peer.complete('a'))['new-session'];
    const b = one(await peer.complete('b'))['new-session'];
    assert.ok(a && b && a !== b);
    const verbose = one(await peer.request({op: 'describe', 'verbose?': 1}));
    assert.ok(verbose.ops.eval.doc && verbose.ops.eval.requires.code && verbose.ops.eval.optional.ns);
    const retained = one(await peer.request({op: 'ls-sessions'})).sessions;
    assert.ok(retained.includes(a) && retained.includes(b));
    const nonsense = 'unknown-Ω';
    const failure = one(await peer.request({op: nonsense, session: a}, 'opaque/😀\n17'));
    assert.equal(failure.op, nonsense);
    assertStatus([failure], 'error', 'unknown-op');
    if (!desc.ops['forward-system-output'])
      assertStatus(await peer.request({op: 'forward-system-output'}), 'error', 'unknown-op');
    assertStatus(await peer.request({op: 'eval'}), 'error', 'no-code');
    assertStatus(await peer.request({op: 'eval', code: 123}), 'error', 'unknown-code-type');
    assertStatus(await peer.request({op: 'eval', code: '42', ns: 'no.such.ns'}), 'error', 'namespace-not-found');
    assertStatus(await peer.request({op: 'eval', session: 'missing', code: '42'}), 'error', 'unknown-session');
    const requestId = 1701;
    const number = one(await peer.request({op:'describe'}, requestId));
    assert.equal(number.id, requestId);
    assert.equal(typeof number.session, 'string');
    assertStatus(await peer.request({op: 'interrupt'}), 'error', 'session-ephemeral');
    assertStatus(await peer.request({op: 'interrupt', session: a}), 'session-idle');
    assertStatus(await peer.request({op: 'lookup'}), 'error', 'lookup-error');
    assertStatus(await peer.request({op: 'completions'}), 'error', 'completions-error');
    assertStatus(await peer.request({op: 'clone', 'out-limit': -1}), 'error', 'clone-error');
    assertStatus(await peer.request({op: 'stdin', session: a, stdin: 42}), 'error', 'stdin-error');
    assertStatus(await peer.request({op: 'eval', session: a, code: Buffer.of(0xff), '-unencoded': ['code']}),
      'error', 'unknown-code-type');
    assertValues(await peer.request({op: 'eval', code: '40 (+ *1 2)'}), '40', '42');
    assertValues(await peer.request({op: 'eval', code: code.fresh}), '["user" nil nil nil nil]');
    for (const session of [a, b]) {
      assertStatus(await peer.request({op: 'close', session}), 'session-closed');
      assertStatus(await peer.request({op: 'eval', session, code: '42'}), 'unknown-session');
    }
    peer.socket.write(Buffer.from('d2:op8:describee'));
    assert.ok((await peer.expect(undefined)).ops.eval);
  } finally {peer.close();}
}

export async function language(port) {
  let peer = await connect(port);
  try {
    const a = await clone(peer);
    const run = (source, extra) => peer.request({op: 'eval', session: a, code: source, ...extra});
    const lookup = async (sym, extra) => one(await peer.request({op:'lookup', session:a, sym, ...extra})).info;
    const complete = async (prefix, extra) => one(await peer.request({op:'completions', session:a, prefix, ...extra})).completions;
    const replies = await run(code.multi, {file: 'price.clj', line: 8, column: 7});
    assert.ok(replies.every(r => r.session === a), JSON.stringify(replies));
    assert.deepEqual(values(replies), ['nil', "#'live.editor/charge", 'nil', 'nil', '42']);
    assert.equal(text(replies, 'out'), 'pricing λ 😀\n');
    assert.equal(text(replies, 'err'), 'notice\n');
    assert.ok(replies.findLastIndex(r => r.out !== undefined) < replies.findIndex(r => r.out === undefined &&
      r.value === 'nil' && replies.indexOf(r) > 1));
    assert.equal(replies.find(r => r.value === '42').ns,'live.editor');
    const info = await lookup('charge');
    assert.equal(info.name, 'charge');
    assert.equal(info.ns, 'live.editor');
    assert.equal(info.file, 'price.clj');
    assert.equal(info.line, 9);
    assert.equal(info.column, 1);
    assert.equal(info.doc, 'Return charge and note.');
    assert.equal(info.arglists, '([x] [x note])');
    assert.equal(info['arglists-str'], info.arglists);
    assert.deepEqual(await lookup('unbound'), []);
    assert.equal((await lookup('if'))['special-form'], 'true');
    const b = await clone(peer, a);
    assertValues(await run(code.history, {session: b}), '["user" 42 nil nil]');
    assertValues(await run(code.history), '["live.editor" 42 nil nil]');
    assertValues(await run('(set! *assert* false)'), 'false');
    const copied = await clone(peer, a);
    assertValues(await run('*assert*', {session: copied}), 'false');
    assertValues(await run('(set! *assert* true)'), 'true');
    assertValues(await run('*assert*', {session: copied}), 'false');
    assertStatus(await peer.request({op: 'close', session: copied}), 'session-closed');
    await run(code.relative, {file: 'relative.clj', line: 33, column: 19});
    assert.equal((await lookup('entry')).column, 19);
    await run(code.replacement);
    assert.equal((await lookup('charge')).doc, 'Charge two.');
    await run(code.disable);
    assert.equal(values(await run(code.alias, {session:b})).at(-1), '42');
    const choices = await complete('price/ch', {session:b, options:{'extra-metadata':['docs', 'arglists']}});
    const found = choices.find(c => c.candidate === 'price/charge');
    assert.equal(found.ns, 'live.editor');
    assert.equal(found.type, 'function');
    assert.equal(found.doc, 'Charge two.');
    assert.ok(found.arglists);
    assert.ok(!choices.some(c => c.candidate === 'price/charge-secret'));
    assert.ok((await complete("#'price/charge-s", {session:b})).some(c => c.candidate === "#'price/charge-secret"));
    assert.ok((await complete('pri', {session:b})).some(c => c.candidate === 'price/' && c.type === 'namespace'));
    assert.ok((await complete('mapi', {ns:'unknown'})).some(c => c.candidate === 'map-indexed'));
    await run(':live.editor/shipping-fee');
    for (const [prefix, target, session] of [[':live.editor/sh', ':live.editor/shipping-fee', b],
      ['::ship', '::shipping-fee', a], ['::pri', '::price/', b], ['::price/sh', '::price/shipping-fee', b]]) {
      assert.ok((await complete(prefix, {session})).some(c => c.candidate === target && c.type === 'keyword'), prefix);
    }
    assert.ok((await complete('ch', {session:b})).some(c => c.candidate === 'charge'));
    assert.equal((await lookup('price/charge', {session:b})).name,'charge');
    assertValues(await run('(str (ns-name *ns*))', {ns:'consumer'}), '"consumer"');
    assertValues(await run('(str (ns-name *ns*))'), '"live.editor"');
    assertValues(await run(code.flags), '[true false]');
    for (const file of ['/src/demo/item.clj', 'C:\\src\\demo\\item.clj']) {
      assertValues(await run(code.basename, {file}), '"item.clj"');
    }
    const file = await peer.request({op:'load-file', session:a, file:code.file, 'file-path':'/tmp/edit.clj','file-name':'edit.clj'});
    assertValues(file, '[42 "/tmp/edit.clj"]');
    assert.ok(file.every(r => !('ns' in r)));
    assert.equal((await lookup('from.editor/load-result')).file, '/tmp/edit.clj');
    const failed = await peer.request({op:'load-file', session:a, file:code['fail-load'], 'file-name':'bad.clj'});
    assertStatus(failed, 'eval-error');
    assertValues(failed);
    assertValues(await run(code['check-load']), '[7 nil "live.editor"]');
    const errors = await run(code['after-issue']);
    assertStatus(errors, 'eval-error');
    assert.match(text(errors, 'err'), /bad charge/u);
    assert.ok(errors.some(r => r.ex && r['root-ex']));
    assertValues(errors, '5', '6', '["bad charge" 6 5]');
    const readError = await run(code['read-issue']);
    assertStatus(readError, 'eval-error');
    assertValues(readError, '5');
    assert.deepEqual(await lookup('never-reached'), []);
    const printError = await run(code['print-issue']);
    assertStatus(printError, 'eval-error');
    assertValues(printError, '77');
    assertValues(await run(code.conditionals), '10');
    assertValues(await run(code.conditionals, {'read-cond':'preserve'}), code.conditionals);
    // Session state belongs to the guest, independently of this connection.
    peer.close();
    peer = await connect(port);
    assertValues(await run('(charge 40)'), '42');
    assertValues(await run('(price/charge 40)', {session:b}), '42');
    assertValues(await run(code['move-existing'], {session:b}), 'nil');
    assertValues(await run(code['remove-existing']), 'transient.editor');
    assertValues(await run(code['after-remove'], {session:b}), '[user nil]');
    assertStatus(await peer.request({op:'close',session:a}),'session-closed');
    assertStatus(await peer.request({op:'close',session:b}),'session-closed');
  } finally {peer.close();}
}

export async function options(port) {
  const peer = await connect(port);
  try {
    const session = await clone(peer);
    const run = message => peer.request({session, ...message});
    const evaluate = (source, extra) => run({op:'eval',code:source,...extra});
    const setup = await evaluate(code.hooks);
    assert.ok(!status(setup,'eval-error'), JSON.stringify(setup));
    const op = async (operation, custom) => one(await run({op:operation,...custom}));
    const lookup = await op('lookup',{sym:'x','lookup-fn':'editor.tools/lookup'});
    assert.deepEqual(lookup.info, {where:'user/x'});
    const complete = await op('completions',{prefix:'y','complete-fn':'editor.tools/complete',options:{'extra-metadata':['docs']}});
    assert.deepEqual(complete.completions, [{candidate:'y',ns:'user',extra:1}]);
    assert.equal((await op('lookup',{sym:'map','lookup-fn':'not.loaded/query'})).info.name,'map');
    assertValues(await evaluate('41',{eval:'editor.tools/evaluate'}), '42');
    const print = 'nrepl.middleware.print/';
    const caught = 'nrepl.middleware.caught/';
    const custom = await evaluate('42', {[print+'print']:'editor.tools/print-number',[print+'options']:{label:'amount'}});
    assertValues(custom, 'amount 42');
    const quota = await evaluate('"😀😀"', {[print+'quota']:6});
    assertValues(quota, '"😀');
    assertStatus(quota,print+'truncated');
    assert.ok(quota.some(r => r[print+'truncated-keys']?.includes('value')));
    const streamed = await evaluate('(range 10)', {[print+'stream?']:1,[print+'buffer-size']:6});
    assert.ok(values(streamed).length > 1);
    assert.equal(values(streamed).join(''), '(0 1 2 3 4 5 6 7 8 9)');
    assert.ok(streamed.some(r => r.ns === 'user' && r.value === undefined));
    const truncated = await evaluate('(range)', {[print+'stream?']:1,[print+'quota']:8});
    assertStatus(truncated, print+'truncated');
    assert.equal(values(truncated).join(''), '(0 1 2 3');
    const problem = await evaluate('(throw (ex-info "oops" {}))',
      {[caught+'caught']:'editor.tools/catch-problem',[caught+'print?']:1});
    assertStatus(problem,'eval-error');
    assert.match(text(problem,'err'),/Caught oops/u);
    assert.ok(problem.some(r => typeof r[caught+'throwable'] === 'string'));
    const missing = await evaluate('41', {[print+'print']:'bad/print',[caught+'caught']:'bad/caught'});
    assertStatus(missing, print+'error', caught+'error');
    assertValues(missing,'41');
    const raw = await evaluate('(println "abcdefghijklmnop") 42', {'out-limit':4});
    assert.equal(text(raw, 'out'), 'abcdefghijklmnop\n');
    assert.ok(raw.filter(r => r.out !== undefined).length > 1);
    assertValues(await evaluate('42', {[print+'keys']:[]}), 42);
    assertValues(await evaluate('42', {[print+'keys']:['value']}), '42');
    await evaluate(code['dynamic-hooks']);
    const branch = await clone(peer, session);
    assert.deepEqual((await op('lookup', {sym:'x', session:branch})).info, {where:'user/x'});
    assert.deepEqual((await op('completions', {prefix:'x'})).completions, [{candidate:'x',ns:'user',extra:0}]);
    assertValues(await evaluate('42', {session:branch}), 'value 42');
    assertValues(await evaluate('42', {[print+'print']:'editor.tools/print-number',
      [print+'options']:{label:'override'}}), 'override 42');
    assert.match(text(await evaluate('(throw (ex-info "dynamic" {}))'), 'err'), /Caught dynamic/u);
    assertStatus(await run({op:'close',session:branch}),'session-closed');
    assertStatus(await run({op:'close'}),'session-closed');
  } finally {peer.close();}
}

export async function concurrent(port) {
  const peer = await connect(port);
  try {
    const a = await clone(peer), b = await clone(peer);
    const run = (source, session = a) => peer.request({op:'eval',code:source,session});
    const supply = stdin => peer.request({op:'stdin',session:a,stdin});
    const start = () => peer.send({op:'eval',session:a,code:'(read-line)'});
    const read = start();
    await peer.expect(read, r => r.status?.includes('need-input'));
    assertValues(await run('(+ 3 4)', b), '7');
    await supply('λ 😀\nnext\n');
    assertValues(await peer.complete(read), '"λ 😀"');
    const copy = await clone(peer, a);
    await peer.request({op:'stdin', session:copy, stdin:'independent\n'});
    assertValues(await run('(read-line)', copy), '"independent"');
    assertStatus(await peer.request({op:'close',session:copy}), 'session-closed');
    assertValues(await run('(read-line)'), '"next"');
    await supply('partial');
    await supply([]);
    assertValues(await run('(read-line)'), '"partial"');
    const done = start();
    await peer.expect(done, r => r.status?.includes('need-input'));
    await supply('');
    assertValues(await peer.complete(done),'nil');
    await supply('one\r');
    await supply('\ntwo\r');
    assertValues(await run('(read-line) (read-line)'), '"one"', '"two"');
    for (const [source, ready] of [[code.interrupt,r => r.out?.includes('loop entered')],
      ['(read-line)', r => r.status?.includes('need-input')]]) {
      const busy = peer.send({op:'eval',session:a,code:source});
      await peer.expect(busy,ready);
      const next = peer.send({op:'eval',session:a,code:'(inc 41)'});
      assertStatus(await peer.request({op:'interrupt',session:a,'interrupt-id':'stale'}),'error','interrupt-id-mismatch');
      assertValues(await run('(inc 9)',b),'10');
      const interrupt = peer.send({op:'interrupt',session:a,'interrupt-id':busy});
      const interrupted = await peer.complete(busy);
      const ack = await peer.complete(interrupt);
      assertStatus(interrupted,'interrupted');
      assert.ok(peer.messages.indexOf(interrupted.at(-1)) < peer.messages.indexOf(ack.at(-1)));
      assertValues(await peer.complete(next),'42');
      assertStatus(await peer.request({op:'interrupt',session:a}),'session-idle');
    }
    const stream = peer.send({op:'eval',session:a,code:'(range)',
      'nrepl.middleware.print/stream?':1,'nrepl.middleware.print/buffer-size':256});
    await peer.expect(stream,r => r.value?.startsWith('(0 1 2 3'));
    await peer.request({op:'interrupt',session:a,'interrupt-id':stream});
    assertStatus(await peer.complete(stream),'interrupted');
    assertValues(await run('(+ 1 2)'), '3');
    const conveyed = await peer.request({op:'eval',session:a,file:'future.clj',code:code.conveyed});
    assert.equal(text(conveyed,'err'),'future Ω\n');
    assertValues(conveyed,'["user" "future.clj"]');
    const waiting = peer.send({op:'eval',session:a,code:code.asynchronous});
    assert.equal(values(await peer.complete(waiting)).at(-1),':scheduled');
    const after = await run(code.release);
    assert.equal(text(after,'out'),'now\n');
    assert.equal(text(await run('(+ 1 1)',b),'out'),'');
    assertValues(await run('(+ 1 1)',a), '2');
    // A disconnected reader must not own the next input sent to its session.
    const other = await connect(port);
    try {
      const read = other.send({op:'eval',session:b,code:'(read-line)'});
      await other.expect(read, r => r.status?.includes('need-input'));
    } finally {other.close();}
    assertValues(await run('42', b), '42');
    const retiring = await clone(peer);
    const blocked = peer.send({op:'eval',session:retiring,code:'(read-line)'});
    await peer.expect(blocked, r => r.status?.includes('need-input'));
    const pending = peer.send({op:'eval',session:retiring,code:'(def queued-should-not-run true)'});
    assertStatus(await peer.request({op:'close',session:retiring}), 'session-closed');
    assertStatus(await peer.complete(blocked), 'interrupted');
    assertStatus(await peer.complete(pending), 'interrupted');
    assertValues(await run("(resolve 'queued-should-not-run)"), 'nil');
    for (const session of [a,b]) assertStatus(await peer.request({op:'close',session}),'session-closed');
  } finally {peer.close();}
}

export async function malformed(port) {
  const effect = code['malformed-effect'];
  const prefix = 'd4:code' + Buffer.byteLength(effect) + ':' + effect + '2:op4:eval';
  for (const frame of ['l1:ae', 'd3:badiee', 'd3:bad' + 'l'.repeat(120) + 'e'.repeat(121), 'd3:bad99999999999:',
    'd3:bad2:\xc3\x28e', 'd3:bad1:\xffe', 'd3:badi' + '9'.repeat(1000) + 'ee', 'di3e1:xe',
    prefix + '2:op4:evale', prefix + '1:xee']) {
    const peer = await connect(port);
    try {
      peer.socket.write(Buffer.from(frame,'latin1'));
      await peer.waitFor(() => peer.closed, 'reject malformed request');
    } finally {peer.close();}
  }
  const short = await connect(port);
  const closed = once(short.socket,'close');
  short.socket.end(prefix);
  await closed;
  const fresh = await connect(port);
  try {
    const response = await fresh.request({op:'eval',code:"(resolve 'should-never-run) (+ 39 3)"});
    assertValues(response,'nil','42');
  } finally {fresh.close();}
}
