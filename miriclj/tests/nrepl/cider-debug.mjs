import assert from 'node:assert/strict';
import {connect, readForms} from './wire.mjs';

const code = await readForms('cider-debug.clj');
const has = (messages, status) => messages.some(reply => reply.status?.includes(status));
const value = messages => {
  const values = messages.filter(message => 'value' in message);
  assert.ok(values.length && !has(messages, 'eval-error'), JSON.stringify(messages));
  return values.at(-1).value;
};
const clone = async peer => (await peer.request({op: 'clone'}))[0]['new-session'];

export async function ciderDebug(port) {
  const peer = await connect(port), other = await connect(port);
  try {
    const session = await clone(peer), second = await clone(peer);
    const send = (op, fields) => peer.send({op, session, ...fields});
    const request = (op, fields) => peer.request({op, session, ...fields});
    const evaluate = name => send('eval', {code: code[name]});
    const finish = async id => value(await peer.complete(id));
    const input = (key, command) => ({op: 'cider/debug-input', session, key, input: command});
    const answer = async (prompt, command) => {
      const replies = await peer.request(input(prompt.key, command));
      assert.ok(!has(replies, 'error'), JSON.stringify(replies));
    };
    const installed = async (ns, name) =>
      (await request('cider/debug-instrumented-defs'))[0].list.some(group => group[0] === ns && group.includes(name));
    const ops = (await request('describe'))[0].ops;
    for (const op of ['init-debugger', 'debug-input', 'debug-instrumented-defs', 'inspect-clear'])
      assert.ok(ops['cider/' + op]);
    assert.ok(has(await request('eval', {code: code.predicate}), 'eval-error'));
    assert.equal(await finish(evaluate('simple')), '42');
    assert.ok(has(await peer.request({op: 'cider/init-debugger'}), 'error'));
    let channel = send('cider/init-debugger'), cursor = peer.messages.length;
    const keys = new Set();
    async function stop(id) {
      // Only a new event can answer this step. Detect an early completion
      // or a broken subscription without waiting for the socket timeout.
      const matches = packet => (packet.id === channel && packet.status?.includes('need-debug-input')) ||
        ((packet.id === id || packet.id === channel) && packet.status?.includes('done'));
      await peer.waitFor(() => peer.messages.slice(cursor).some(matches), 'a debugger prompt');
      const prompt = peer.messages.slice(cursor).find(matches);
      assert.ok(prompt.key, JSON.stringify(peer.messages.slice(cursor)));
      cursor = peer.messages.indexOf(prompt, cursor) + 1;
      assert.equal(prompt.session, session);
      assert.equal(prompt.id, channel);
      assert.equal(typeof prompt.key, 'string');
      assert.ok(!keys.has(prompt.key));
      keys.add(prompt.key);
      return prompt;
    }
    const step = async (id, prompt, command) => {
      await answer(prompt, command);
      return stop(id);
    };
    const file = 'cider/charge.clj', ns = 'cider.debugger';
    const definition = send('load-file', {file: code.definitions, 'file-path': file});
    assert.equal(await finish(definition), "#'cider.debugger/charge");
    assert.ok(await installed(ns, 'charge'));
    const call = evaluate('call');
    let prompt = await stop(call);
    assert.equal(prompt.file, file);
    assert.equal(prompt.line, code.definitions.split('(defn')[0].split('\n').length);
    assert.equal(prompt.column, 1);
    assert.equal(prompt.code, code.definitions.slice(code.definitions.indexOf('(defn')));
    assert.equal(prompt['original-id'], definition);
    assert.equal(prompt['original-ns'], ns);
    assert.deepEqual(prompt.coor, [3, 2, 1]);
    assert.equal(prompt['debug-value'], '40');
    assert.deepEqual(prompt.locals.filter(([name]) => name === 'amount'), [['amount', '40']]);
    assert.ok(prompt.locals.some(([name]) => name === 'unused'));
    for (const op of ['next', 'eval', 'inject', 'locals', 'stacktrace', 'quit'])
      assert.ok(prompt['input-type'].includes(op));
    const original = prompt.key;
    for (const bad of [input('stale', ':quit'), input(original, 123), {...input(original, ':quit'), session: second}])
      assert.ok(has(await peer.request(bad), 'error'));
    assert.ok(has(await other.request(input(original, ':quit')), 'error'));
    assert.ok(has(await other.request({op: 'cider/init-debugger', session}), 'error'));
    assert.equal(value(await peer.request({op: 'eval', session: second, code: code.simple})), '42');

    // The user's eval is serialized, but synchronous CIDER tooling must
    // be able to use this session before the debugger is resumed.
    const queued = evaluate('simple');
    assert.ok((await request('cider/complete', {prefix: 'char', ns}))[0].completions.some(
      candidate => candidate.candidate === 'charge'));
    assert.deepEqual((await request('cider/eldoc', {sym: 'charge', ns}))[0].eldoc, [['amount']]);
    assert.equal((await request('cider/info', {sym: 'charge', ns}))[0].file, file);
    assert.ok(!peer.messages.some(message => message.id === queued));
    prompt = await step(call, prompt, code.evaluate);
    assert.equal(prompt['debug-value'], '[40 11 "cider.debugger" 1]');
    prompt = await step(call, prompt, code['syntax-quote']);
    assert.equal(prompt['debug-value'], '(clojure.core/+ 1 2)');
    assert.ok(has(await peer.request(input(original, ':quit')), 'error'));
    for (const command of [code.fail, code.invalid, code['bad-coordinate'], ':unknown']) {
      const start = peer.messages.length;
      prompt = await step(call, prompt, command);
      const event = peer.messages.slice(start).find(m => m.id === channel && m.status?.includes('eval-error'));
      assert.ok(event?.causes?.[0]?.message && event['caught-msg'], JSON.stringify(event));
    }
    prompt = await step(call, prompt, ':stacktrace');
    const stack = peer.messages.find(m => m.id === channel && m.status?.includes('stack'));
    assert.ok(stack?.causes?.[0]?.stacktrace?.some(frame => frame.fn === 'charge' && frame.file === file),
              JSON.stringify(stack));
    prompt = await step(call, prompt, ':locals');
    assert.match(prompt.inspect, /amount/u);
    prompt = await step(call, prompt, ':inspect-prompt');
    assert.equal(prompt['input-type'], 'expression');
    assert.ok(prompt.prompt);
    prompt = await step(call, prompt, code.inspect);
    assert.match(prompt.inspect, /40.*11/u);
    assert.match(value(await request('cider/inspect-push', {idx: 1})), /11/u);
    assert.match(value(await request('cider/inspect-pop')), /40/u);
    assert.ok(!has(await request('cider/inspect-clear'), 'error'));
    assert.ok(has(await request('cider/inspect-refresh'), 'error'));
    prompt = await step(call, prompt, ':inspect');
    assert.match(prompt.inspect, /40/u);
    prompt = await step(call, prompt, code.replace);
    assert.equal(prompt['debug-value'], '2');
    await answer(prompt, ':next');
    assert.equal(await finish(call), '43');
    assert.equal(await finish(queued), '42');
    assert.equal(await finish(evaluate('observe')), '1');
    assert.equal(value(await request('eval', {code: code.call, session: second})), '42');
    assert.equal(await finish(evaluate('outside')), '42');
    assert.equal(await finish(evaluate('observe')), '3');

    const defn = send('eval', {code: code.instrument, file: 'demo.clj', line: 7});
    assert.equal(await finish(defn), "#'user/double-charge");
    assert.ok(await installed('user', 'double-charge'));
    const twice = evaluate('twice');
    prompt = await stop(twice);
    assert.equal(prompt['original-id'], defn);
    assert.equal(prompt.code, code.instrument.slice(code.instrument.indexOf('(defn')));
    assert.equal(prompt.line, 8);
    assert.deepEqual(prompt.coor, [3, 1]);
    assert.equal(prompt['debug-value'], '20');
    prompt = await step(twice, prompt, ':continue');
    assert.equal(prompt['debug-value'], '21');
    await answer(prompt, ':continue-all');
    assert.equal(await finish(twice), '[41 43]');
    const trace = {ns:'user', sym:'double-charge'};
    await request('cider/toggle-trace-var', trace);
    assert.ok(await installed('user', 'double-charge'));
    await finish(evaluate('redefine'));
    assert.ok(!await installed('user', 'double-charge'));
    assert.equal(await finish(evaluate('plain')), '42');
    await finish(evaluate('instrument'));
    await request('cider/undef', trace);
    assert.ok(!await installed('user', 'double-charge'));

    const nested = evaluate('nested');
    prompt = await stop(nested);
    assert.equal(prompt['debug-value'], '1');
    prompt = await step(nested, prompt, code.out);
    assert.equal(prompt['debug-value'], '3');
    prompt = await step(nested, prompt, code.here);
    assert.equal(prompt['debug-value'], '4');
    await answer(prompt, ':next');
    assert.equal(await finish(nested), '10');
    const traced = evaluate('nested');
    await answer(await stop(traced), ':trace');
    const output = await peer.complete(traced);
    assert.equal(value(output), '10');
    assert.match(output.map(r => r.out).join(''), /2 => 2.*4 => 4/su);
    await finish(evaluate('sentinel'));
    const predicate = evaluate('predicate');
    prompt = await step(predicate, await stop(predicate), ':eval');
    prompt = await step(predicate, prompt, code.simple);
    assert.equal(prompt['debug-value'], '42');
    await answer(prompt, code['inject-false']);
    assert.equal(await finish(predicate), ':no');
    assert.equal(await finish(evaluate('history')), '[:no :prior]');
    const inject = evaluate('nil-result');
    await answer(await stop(inject), code['inject-nil']);
    assert.equal(await finish(inject), 'nil');
    const metadata = evaluate('metadata');
    await answer(await stop(metadata), code['inject-with-meta']);
    assert.equal(await finish(metadata), ':preserved');
    const loop = evaluate('loop');
    prompt = await stop(loop);
    assert.equal(prompt['debug-value'], '2');
    prompt = await step(loop, prompt, ':next');
    assert.equal(prompt['debug-value'], '1');
    await answer(prompt, ':continue');
    assert.equal(await finish(loop), '0');
    const js = evaluate('js');
    prompt = await stop(js);
    prompt = await step(js, prompt, code['js-identity']);
    assert.equal(prompt['debug-value'], 'true');
    prompt = await step(js, prompt, ':inspect');
    assert.match(prompt.inspect, /20.*22/u);
    await answer(prompt, ':next');
    assert.match(await finish(js), /js\/Array/u);
    assert.match(await finish(evaluate('skipped')), /hello x.*:selected.*js\/Array/u);
    assert.equal(await finish(evaluate('opt-out')), '42');
    const light = evaluate('light');
    assert.equal(await finish(light), '42');
    assert.ok(peer.messages.some(m => m.id === channel && m.status?.includes('enlighten') && m['debug-value'] === '42'));
    const conditional = evaluate('conditional');
    prompt = await stop(conditional);
    assert.equal(prompt['debug-value'], '42');
    await answer(prompt, ':next');
    assert.equal(await finish(conditional), '[41 42]');

    // A false #dbg skips the entire subtree, including a nested predicate,
    // but leaves the sibling stop and program effects intact. On the true
    // visit inject into the operand and follow the result up to the call.
    const guarded = evaluate('guarded');
    await finish(guarded);
    assert.ok(await installed('user', 'watched-charge'));
    const visits = evaluate('guarded-visits');
    prompt = await stop(visits);
    assert.deepEqual(prompt.coor, [3, 2, 2]);
    assert.equal(prompt['debug-value'], '1');
    prompt = await step(visits, prompt, ':next');
    assert.equal(prompt['original-id'], guarded);
    assert.deepEqual(prompt.coor, [3, 2, 1, 1, 1]);
    assert.equal(prompt['debug-value'], '41');
    prompt = await step(visits, prompt, code.replace);
    assert.deepEqual(prompt.coor, [3, 2, 1, 1]);
    assert.equal(prompt['debug-value'], '43');
    prompt = await step(visits, prompt, ':next');
    assert.deepEqual(prompt.coor, [3, 2, 1]);
    assert.equal(prompt['debug-value'], '43');
    prompt = await step(visits, prompt, ':next');
    assert.deepEqual(prompt.coor, [3, 2, 2]);
    await answer(prompt, ':next');
    assert.equal(await finish(visits), '[42 44 [40 :body 41 :inner :body]]');

    // Shared code checks the calling session. An unsubscribed call runs
    // no predicate, and :continue-all suppresses it on the next visit.
    const repeat = {op: 'eval', session: second, code: code['guarded-repeat']};
    assert.equal(value(await peer.request(repeat)), '[43 43 [:body :body]]');
    const subscription = peer.send({op: 'cider/init-debugger', session: second});
    const repeated = peer.send(repeat);
    const local = await peer.expect(subscription, m => m.status?.includes('need-debug-input'));
    assert.equal(local.session, second);
    assert.equal(local['original-id'], guarded);
    assert.equal(local['debug-value'], '41');
    assert.ok(!has(await peer.request({...input(local.key, ':continue-all'), session: second}), 'error'));
    assert.equal(await finish(repeated), '[43 43 [41 :inner :body :body]]');

    const recur = evaluate('guarded-recur');
    prompt = await stop(recur);
    assert.equal(prompt['debug-value'], '1');
    prompt = await step(recur, prompt, ':next');
    assert.equal(prompt['debug-value'], '0');
    await answer(prompt, ':next');
    assert.equal(await finish(recur), '[0 [2 1]]');

    // Revisit a guarded tail IF with a truthy number. A nested nil
    // suppresses both its stop and its overlay, then the parent stops.
    const begin = peer.messages.length, branch = evaluate('guarded-branch');
    prompt = await stop(branch);
    assert.equal(prompt['debug-value'], '20');
    prompt = await step(branch, prompt, ':next');
    assert.equal(prompt['debug-value'], '42');
    await answer(prompt, ':continue');
    assert.equal(await finish(branch), '42');
    assert.ok(!has(peer.messages.slice(begin), 'enlighten'));

    // The guard covers try/catch/finally helpers and nested exception
    // probes. Independently called and returned functions still stop.
    const helpers = evaluate('guarded-helpers');
    prompt = await stop(helpers);
    assert.match(prompt.code, /defn watched-arg/u);
    assert.equal(prompt['debug-value'], '40');
    await answer(prompt, ':next');
    assert.equal(await finish(helpers), ':finally');
    const later = evaluate('guarded-later');
    prompt = await stop(later);
    assert.equal(prompt['original-id'], helpers);
    assert.equal(prompt['debug-value'], '39');
    await answer(prompt, ':continue');
    assert.equal(await finish(later), '42');
    assert.equal(await finish(evaluate('guarded-restart')), '42');

    // A top-level do expands its children separately. Guard the whole
    // visit, leaving functions defined inside it ready for later calls.
    const group = evaluate('guarded-top');
    prompt = await stop(group);
    assert.equal(prompt['debug-value'], '41');
    await answer(prompt, ':continue');
    assert.equal(await finish(group), '[42 [:test :body]]');
    const liveGroup = evaluate('guarded-top-live');
    prompt = await stop(liveGroup);
    assert.equal(prompt['debug-value'], '42');
    await answer(prompt, ':next');
    assert.equal(await finish(liveGroup), '[:test :body :active]');

    assert.equal(await finish(evaluate('normal')), '42');
    for (const [command, result] of [[':next', ':caught'], [code.recover, '42']]) {
      const exception = evaluate('exception');
      prompt = await stop(exception);
      assert.match(prompt['caught-msg'], /declined/u);
      assert.ok(prompt.locals.some(([name, value]) => name === 'price' && value === '41'));
      await answer(prompt, command);
      assert.equal(await finish(exception), result);
    }
    const nestedException = evaluate('nested-exception');
    prompt = await stop(nestedException);
    assert.match(prompt['caught-msg'], /declined/u);
    assert.deepEqual(prompt.coor, [3, 2, 2]);
    await answer(prompt, '{:response :inject :code 41}');
    assert.equal(await finish(nestedException), '42');
    assert.equal(await finish(evaluate('restarts')), '42');
    const closure = evaluate('closure');
    prompt = await step(closure, await stop(closure), code.captured);
    assert.equal(prompt['debug-value'], '[20 22 "cider.capture"]');
    await answer(prompt, ':next');
    assert.equal(await finish(closure), '42');

    const quit = evaluate('quit');
    await answer(await stop(quit), ':quit');
    assert.equal(await finish(quit), 'QUIT');
    assert.equal(await finish(evaluate('observe')), '4');
    const busy = evaluate('nested');
    prompt = await stop(busy);
    const pending = evaluate('simple');
    const interrupt = send('interrupt', {'interrupt-id': busy});
    const interrupted = await peer.complete(busy);
    assert.ok(has(interrupted, 'interrupted'));
    const ack = await peer.complete(interrupt);
    assert.ok(peer.messages.indexOf(interrupted.at(-1)) < peer.messages.indexOf(ack.at(-1)));
    assert.ok(has(await peer.request(input(prompt.key, ':quit')), 'error'));
    assert.equal(await finish(pending), '42');

    // Interrupt while a query hook is waiting for stdin inside the stop.
    // Both requests must finish and release the session's input waiter.
    const blocked = evaluate('nested-query');
    await stop(blocked);
    const nestedQuery = send('lookup', {sym: 'charge', 'lookup-fn': 'user/waiting-lookup'});
    await peer.expect(nestedQuery, r => r.status?.includes('need-input'));
    await request('interrupt', {'interrupt-id': blocked});
    for (const id of [nestedQuery, blocked]) assert.ok(has(await peer.complete(id), 'interrupted'));
    const read = evaluate('read');
    await peer.expect(read, r => r.status?.includes('need-input'));
    await request('stdin', {stdin: 'ready\n'});
    assert.equal(await finish(read), '"ready"');

    const displaced = evaluate('nested');
    prompt = await stop(displaced);
    const old = channel;
    channel = send('cider/init-debugger');
    await peer.complete(old);
    assert.ok(has(await peer.complete(displaced), 'interrupted'));
    assert.ok(has(await peer.request(input(prompt.key, ':quit')), 'error'));
    const closing = evaluate('nested');
    await stop(closing);
    await request('close');
    await peer.complete(channel);
    assert.ok(has(await peer.complete(closing), 'interrupted'));

    // A disconnected owner releases the old session even when stopped.
    const remaining = await clone(other);
    const disconnected = other.send({op: 'cider/init-debugger', session: remaining});
    other.send({op: 'eval', session: remaining, code: code.nested});
    await other.expect(disconnected, m => m.status?.includes('need-debug-input'));
    other.close();
    assert.equal(value(await request('eval', {session: remaining, code: code.call})), '42');
    await request('close', {session: remaining});
    await request('close', {session: second});
  } finally {peer.close(); other.close();}
}
