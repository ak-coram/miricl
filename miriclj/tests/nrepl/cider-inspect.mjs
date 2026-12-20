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
    const output = replies => replies.map(r => r.out).join('');
    assert.equal(output(await run('previous')), '[10 20 30 [40]]\n');
    assert.match(output(await run('prefixed')), /^items \[10\n +20\]\n$/u);
    const wrapped = printed(await run('pretty', pretty));
    assert.match(wrapped, /\n/u);
    assert.equal(wrapped.replace(/\s+/gu, ' '), '[10 20 30 [40]]');
    assert.equal(printed(await run('pretty', {...plain, [print + 'options']: {level: 1}})), '[10 20 30 #]');
    const show = (name, options = {}) => run(name, {...pretty, [print + 'options']: options});
    assert.equal(printed(await run('js-pretty', plain)), '{:items #object[js/Array 2]}');
    assert.equal(printed(await show('js-pretty')), '{:items #js [2 3]}');
    assert.equal(printed(await run('js-pretty', {...pretty, [print + 'print']: 'cider.nrepl.pprint/pprint',
      [print + 'options']: {}})), '{:items #js [2 3]}');
    assert.equal(printed(await show('js-pretty', {js: 'false'})), '{:items #object[js/Array 2]}');
    assert.equal(printed(await show('js-pretty', {full: 'true', js: []})), '{:items #object[js/Array 2]}');
    assert.equal(printed(await show('js-pretty', {full: 1, length: 1})), '{:items #js [2 ...]}');
    assert.equal(printed(await show('js-pretty', {level: 1})), '{:items #js [...]}');
    assert.equal(printed(await show('pretty-pending', {full: 1, realize: 0})), '[#js [1 2] (#<lazy>)]');
    assert.equal(printed(await show('pretty-tail', {length: 1})), '(1 ...)');
    assert.match(printed(await show('pretty-full', {full: 'true'})), /50\s+51\)$/u);
    for (const [name, options] of [['pretty-wrap', {width: 24}], ['pretty-lazy', {}],
      ['pretty-full-wrap', {full: 1, width: 20}]]) {
      const replies = await show(name, options);
      assert.equal(printed(replies) + '\n', output(replies));
      assert.ok(replies.filter(r => r.value).length > 1);
    }
    assert.equal(printed(await run('lazy', {...pretty, [print + 'options']: {length: 2}})), '(0 1 ...)');
    const short = await run('lazy', {...pretty, [print + 'quota']: 3});
    assert.equal(printed(short), '(0 ');
    assert.ok(short.some(r => r.status?.includes(print + 'truncated')));
    const unbounded = await run('lazy', {...pretty, [print + 'quota']: 3, [print + 'options']: {full: 1}});
    assert.equal(printed(unbounded), '(0 ');
    assert.ok(unbounded.some(r => r.status?.includes(print + 'truncated')));
    const invalid = await show('js-pretty', {js: 'maybe'});
    assert.ok(invalid.some(r => r.status?.includes('eval-error')), JSON.stringify(invalid));
    assert.equal(printed(await show('js-pretty')), '{:items #js [2 3]}');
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

    const define = () => inspect('def-current-value', {ns: 'user', 'var-name': 'inspected-value'});
    const child = idx => inspect('push', {idx});
    assert.match(value(await run('js-nested', page)), /\(:value "#object\[js\/Object\]" 0\)/u);
    const object = await child(0);
    assert.match(object, /roles.*\(:value "Array\(5\)" 0\)/u);
    assert.match(object, /email.*#<getter>/u);
    assert.match(printed(await action('print-current-value', pretty)), /#js .*first-child.*#<getter>/su);
    assert.ok((await action('push', {idx: 1})).some(r => r.status?.includes('error')));

    // A clone owns its own view. Holes don't allocate a selectable child.
    const other = (await peer.request({op: 'clone', session}))[0]['new-session'];
    assert.ok((await action('refresh', {session: other})).some(r => r.status?.includes('error')));
    const sparse = value(await run('js-sparse', {...page, session: other}));
    assert.match(sparse, /#<hole>.*\(:value "undefined" 0\)/u);
    assert.match(await inspect('next-page', {session: other}), /last/u);
    await peer.request({op: 'close', session: other});
    assert.ok((await action('refresh', {session: other})).some(r => r.status?.includes('unknown-session')));

    // Selection keeps the displayed identity even after property replacement.
    assert.equal(value(await run('js-replace')), '#object[js/Array 1]');
    assert.match(await child(0), /first-child.*\(:value "null" 1\)/u);
    await define();
    assert.equal(value(await run('js-old')), 'true');
    await run('js-listen');
    assert.equal(await inspect('tap-indexed', {idx: 0}), 'true');
    assert.match(await child(1), /JS null/u);
    await define();
    assert.equal(value(await run('saved')), 'nil');
    assert.match(await inspect('next-sibling'), /JS undefined/u);
    await define();
    assert.equal(value(await run('saved')), '#js/undefined');
    assert.match(await inspect('next-sibling'), /JS Boolean false/u);
    assert.equal(await inspect('tap-current-value'), 'true');
    assert.equal(value(await run('js-received')), '["first-child" false]');
    assert.match(await inspect('pop'), /\[2\].*undefined/u);
    assert.match(await inspect('prev-page'), /first-child/u);
    assert.match(await inspect('next-page'), /false/u);
    assert.match(await inspect('next-page'), /42n/u);
    assert.match(await child(0), /JS BigInt 42n/u);
    await define();
    assert.equal(value(await run('saved')), '42N');
    await inspect('pop');
    await inspect('pop');
    assert.equal(value(await run('js-change')), '#object[js/Array 2]');
    assert.match(await inspect('refresh'), /roles.*Array\(2\)/u);
    assert.match(await child(0), /new-child.*after-pop/u);

    assert.match(value(await run('js-keys', page)), /inspection-key.*Map\(1\)/u);
    await child(0);
    await define();
    assert.equal(value(await run('js-key')), 'true');
    assert.match(await inspect('next-sibling'), /JS Map\(1\)/u);
    await child(0);
    await define();
    assert.equal(value(await run('js-map-key')), 'true');
    assert.equal((await run('js-finish')).filter(r => 'value' in r).at(-1).value, '0');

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
