import assert from 'node:assert/strict';
import {readForms, connect} from './wire.mjs';

export async function ciderInspect(port) {
  const code = await readForms('cider-inspect.clj');
  const peer = await connect(port);
  try {
    const session = (await peer.request({op: 'clone'}))[0]['new-session'];
    const run = (name, args) => peer.request({op: 'eval', session, code: code[name], ...args});
    const action = (name, args) => peer.request({op: 'cider/inspect-' + name, session, ...args});
    const value = replies => {
      const row = replies.find(r => 'value' in r);
      assert.ok(row, JSON.stringify(replies));
      return row.value;
    };
    const inspect = async (...args) => value(await action(...args));
    const print = 'nrepl.middleware.print/';
    const plain = {[print + 'print']: 'cider.nrepl.pprint/pr', [print + 'stream?']: []};
    const pretty = {[print + 'print']: 'cider.nrepl.pprint/clojure-pprint', [print + 'stream?']: '1',
      [print + 'buffer-size']: 3, [print + 'quota']: 1024, [print + 'options']: {'right-margin': 5}};
    const printed = replies => {
      assert.ok(!replies.some(r => r.status?.includes(print + 'error')), JSON.stringify(replies));
      return replies.map(r => r.value).join('');
    };
    assert.equal(printed(await run('pretty', plain)), '[10 20 30 [40]]');
    const wrapped = printed(await run('pretty', pretty));
    assert.match(wrapped, /\n/u);
    assert.equal(wrapped.replace(/\s+/gu, ' '), '[10 20 30 [40]]');
    assert.equal(printed(await run('pretty', {...plain, [print + 'options']: {level: 1}})), '[10 20 30 #]');
    assert.equal(printed(await run('lazy', {...pretty, [print + 'options']: {length: 2}})), '(0 1 ...)');
    const short = await run('lazy', {...pretty, [print + 'quota']: 3});
    assert.equal(printed(short), '(0 ');
    assert.ok(short.some(r => r.status?.includes(print + 'truncated')));
    await run('hook');
    const page = {inspect: 'true', 'page-size': 2};
    const multiple = (await run('multiple', page)).filter(r => 'value' in r);
    assert.equal(multiple.length, 1);
    assert.match(multiple[0].value, /42/u);
    assert.match(value(await run('nested', page)), /\(:value "42" 1\)/u);
    assert.match(await inspect('push', {idx: 0}), /\(:value "10" 0\)/u);
    assert.match(await inspect('next-sibling'), /42/u);
    assert.equal(await inspect('print-current-value'), '42');
    assert.equal(printed(await action('print-current-value', pretty)), '42');
    assert.equal(printed(await action('print-current-value', {
      [print + 'print']: 'user/inspect-print', [print + 'options']: {label: 'answer'}})), 'answer 42');
    const bad = await action('def-current-value', {ns: 'user', 'var-name': 'invalid/name'});
    assert.ok(bad.some(r => r.status?.includes('error')));
    assert.match(await inspect('def-current-value', {ns: 'user', 'var-name': 'inspected-value'}), /42/u);
    assert.equal(value(await run('saved')), '42');
    assert.match(await inspect('next-sibling'), /nil/u);
    assert.match(await inspect('previous-sibling'), /42/u);
    assert.match(await inspect('previous-sibling'), /20/u);
    assert.match(await inspect('pop'), /42/u);
    assert.match(await inspect('next-page'), /\(:value "nil" 0\)/u);
    assert.match(await inspect('prev-page'), /42/u);
    assert.ok((await action('push', {idx: -1}))[0].status.includes('error'));
    assert.ok((await action('refresh', {'page-size': 0}))[0].status.includes('error'));
    assert.match(await inspect('refresh'), /42/u);
    assert.match(await inspect('toggle-view-mode'), /Metadata/u);
    assert.match(await inspect('display-analytics'), /Types/u);
    assert.equal(await inspect('tap-current-value'), 'true');
    assert.equal(await inspect('tap-indexed', {idx: 0}), 'true');
    assert.match(value(await run('lazy', page)), /\(:value "1" 1\)/u);
    assert.match(await inspect('next-page'), /\(:value "3" 1\)/u);
    await run('problem');
    assert.match(await inspect('last-exception', {index: 0}), /outer/u);
    assert.match(await inspect('last-exception', {index: 1, 'ex-data': 'true'}), /:cause/u);

    const channel = peer.send({op: 'cider/out-subscribe', session});
    await peer.expect(channel);
    assert.equal(value((await run('deferred')).slice(-2)), ':started');
    const replies = await run('release');
    assert.equal(replies.map(r => r.out).join(''), 'foreground\n');
    await peer.expect(channel, r => r.out === 'background Ω\n');
    await peer.expect(channel, r => r.err === 'background error\n');
    await peer.request({op: 'cider/out-unsubscribe', session});
    await peer.complete(channel);
    const again = peer.send({op: 'cider/out-subscribe', session});
    await peer.expect(again);
    await peer.request({op: 'close', session});
    await peer.complete(again);
  } finally {peer.close();}
}
